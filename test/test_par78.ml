open Ocaml_opencode_lib

(* par78 TUI tail vs original v2.5.1:
   - steer/queue footer duration anchors at admit, not drain;
     marker-era turn metrics anchor on first input after idle.
   - permission Reject settles Step interrupted (footer line).
   - busy !shell applies immediately, $/output gap blank line.
   - configured model without variants gets default effort
     variants (ctrl+t cycles, palette lists Switch model variant);
     variant switch appends model-switched before the user row.
   - home slash /mo: session-route commands absent, so
     automation/btw/review rank ahead.
   - same-read ESC ESC is Alt+Escape, not two presses.
   - stale catalog snapshot must not clobber model display label. *)

let assert_ cond msg = if not cond then failwith msg

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let render state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> String.concat "\n"

let make_state () =
  let session = Session.create_new ~title:"Par78" () in
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~model_label:"Only Custom" ~provider_label:"Custom Prov"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  (session, Tui_app.create ~width:120 ~height:36 tui)

let () =
  (* --- steer admit time survives drain into history --- *)
  let session, state = make_state () in
  Session.add_user session "first question";
  let state, _ = Tui_app.submit_prompt state "first" in
  let state, _ = Tui_app.submit_prompt state "steer me" in
  let admitted_at =
    match state.queued with
    | [ entry ] -> entry.pending_admitted_at
    | _ -> failwith "one pending steer"
  in
  Thread.delay 0.05;
  let transport _request emit _ask =
    emit (Turn.Text_delta { id = "t"; text = "ok"; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let _state, result = Tui_app.drive ~transport state "first" in
  assert_ (result = Ok ()) "drive ok";
  let steer_time =
    Session.history session
    |> List.find_map (function
         | Message.User m when m.text = "steer me" ->
             Some (Message.time_created (Message.User m))
         | _ -> None)
  in
  assert_ (steer_time = Some admitted_at)
    "steer user message keeps admit time, not drain time";

  (* --- marker-era turn metrics: steer does not reset anchor --- *)
  let model : Message.model_ref =
    { id = "m0"; providerID = "p0"; variant = None }
  in
  let tokens output : Message.tokens =
    { input = 0.; output; reasoning = 0.; cache_read = 0.; cache_write = 0. }
  in
  let step id created streamed completed output =
    Message.assistant ~id ~agent:"build" ~model ~time_created:created
      ~time_streamed:streamed ~time_completed:completed
      ~tokens:(tokens output)
      [ Message.Text { text = "x"; native = None } ]
  in
  let messages =
    [
      Message.idle "succeeded";
      Message.user ~time_created:4000L "go";
      step "msg_a" 4000L 6000L 6000L 30.;
      Message.user ~time_created:7500L "steer";
      step "msg_b" 7500L 9500L 10000L 30.;
    ]
  in
  let map = Tui_message.turn_metrics_map messages in
  let duration, tps = Hashtbl.find map "msg_b" in
  assert_ (duration = Some 6000) "duration from first input after idle";
  assert_
    (match tps with Some v -> Float.abs (v -. 15.) < 0.001 | None -> false)
    "tps aggregates across steer";

  (* --- permission Reject footer: interrupted, no Error row --- *)
  let rejected =
    Message.assistant ~agent:"build" ~model
      ~error:
        {
          Message.type_ = "aborted";
          message = "Step interrupted";
          status = None;
          retryAfterMs = None;
        }
      ~time_created:1000L ~time_completed:3000L
      [ Message.Text { text = "partial"; native = None } ]
  in
  let lines =
    Tui_message.message_lines ~color:false ~width:100
      ~model_name:"Only Custom" ~duration:2000 rejected
    |> String.concat "\n"
  in
  assert_ (contains lines "interrupted") "reject footer interrupted";
  assert_ (not (contains lines "Error")) "reject footer suppresses Error";

  (* --- shell gap blank line between $ command and output --- *)
  let shell_msg =
    Message.shell ~shellID:"sh1" ~command:"echo hi" ~status:"exited" ~exit:0.
      ~output:{ Message.output = "hi\n"; cursor = 3; size = 3; truncated = false } ()
  in
  let lines =
    Tui_message.message_lines ~color:false ~width:100 shell_msg
  in
  let rec has_gap = function
    | a :: b :: c :: _ when contains a "$ echo hi" ->
        not (contains b "hi") && not (contains b "$") && contains c "hi"
    | _ :: rest -> has_gap rest
    | [] -> false
  in
  assert_ (has_gap lines) "shell $/output gap blank line";

  (* --- configured model, no variants: default effort variants --- *)
  let config =
    match
      (match
         Json.parse
           {|{"model":"custom/only custom","provider":{"custom":{"npm":"@ai-sdk/openai-compatible","name":"Custom Prov","options":{"baseURL":"http://127.0.0.1:1/v1"},"models":{"only custom":{"name":"Only Custom"}}}}}|}
       with
       | Ok json ->
           let normalized, _ = Config_load.normalize_legacy json in
           Config.decode normalized
       | Error _ -> assert false)
    with
    | Ok (config, _) -> config
    | Error _ -> assert false
  in
  let catalog, _ = Models_catalog.apply_config [] config in
  (match Models_catalog.find_model catalog "custom" "only custom" with
   | Some info ->
       let ids =
         List.map (fun (v : Models_catalog.variant) -> v.id) info.variants
       in
       assert_ (List.mem "low" ids)
         ("default effort variants derived: " ^ String.concat "," ids)
   | None -> assert false);

  (* --- switch_model: first record silent, variant change rows --- *)
  let session = Session.create_new ~title:"Switch" () in
  let m variant : Message.model_ref =
    { id = "only custom"; providerID = "custom"; variant }
  in
  assert_ (Session.switch_model session (m None)) "first record";
  assert_ (Session.history session = []) "no row for first model";
  assert_ (not (Session.switch_model session (m (Some "default"))))
    "default variant is unchanged";
  assert_ (Session.switch_model session (m (Some "low")))
    "variant change switches";
  (match Session.history session with
   | [ Message.ModelSelected _ ] -> ()
   | _ -> failwith "model-switched row appended");

  (* --- home slash /mo ordering --- *)
  let home_session = Session.create_new () in
  let home_tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false home_session
  in
  let state = Tui_app.create ~width:120 ~height:36 home_tui in
  let state =
    Tui_app.set_candidates state
      { Tui_input.no_candidates with
        commands = Tui_slash.completion_options () }
  in
  let state, _ =
    List.fold_left
      (fun (state, _) c ->
        Tui_app.step_input state (Tui_input.Char (String.make 1 c)))
      (state, Tui_app.Continue) [ '/'; 'm'; 'o' ]
  in
  let shown = render state in
  let pos needle =
    let rec go i =
      if i + String.length needle > String.length shown then -1
      else if String.sub shown i (String.length needle) = needle then i
      else go (i + 1)
    in
    go 0
  in
  assert_ (pos "/automation" >= 0) "automation offered on home";
  assert_ (pos "/timeline" < 0) "session commands absent on home";
  assert_ (pos "/rename" < 0) "rename absent on home";
  assert_ (pos "/compact" < 0) "compact absent on home";
  assert_
    (pos "/automation" < pos "/btw" && pos "/btw" < pos "/review")
    "automation/btw/review order on home /mo";

  (* --- same-read ESC ESC is Alt+Escape --- *)
  let d = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed d "\027\027";
  let rec drain acc =
    match Tui_notty.decoder_next d with
    | Some event -> drain (event :: acc)
    | None -> List.rev acc
  in
  (match drain [] with
   | [ `Key (`Escape, mods) ] ->
       assert_ (List.mem `Meta mods) "same-read pair is alt+escape"
   | _ -> failwith "same-read ESC ESC must be one alt+escape event");

  (* --- stale label snapshot does not clobber display name --- *)
  let _session, state = make_state () in
  let state =
    Tui_app.set_model_labels state ~provider:"p0" ~model:"m0"
      ~model_label:"m0" ~provider_label:"p0" ~context_limit:None
  in
  let tui = Tui_app.tui state in
  assert_ (tui.Tui.model_label = "Only Custom")
    "model label survives id snapshot";
  assert_ (tui.Tui.provider_label = "Custom Prov")
    "provider label survives id snapshot";
  let state =
    Tui_app.set_model_labels state ~provider:"p0" ~model:"m0"
      ~model_label:"" ~provider_label:"" ~context_limit:None
  in
  assert_ ((Tui_app.tui state).Tui.model_label = "Only Custom")
    "empty label snapshot does not clear display name";
  print_endline "test_par78 ok"
