open Ocaml_opencode_lib

(* mem2: transcript/render cache bounds, dim backdrop output,
   2MB single assistant text must not stack-overflow. *)

let rss_mb () =
  let channel = open_in "/proc/self/status" in
  let rec go () =
    match input_line channel with
    | line ->
        if String.length line > 6 && String.sub line 0 6 = "VmRSS:" then begin
          close_in channel;
          match
            String.split_on_char ' ' line
            |> List.filter (fun s -> s <> "" && s <> "\t")
          with
          | _ :: kb :: _ -> float_of_string kb /. 1024.
          | _ -> 0.
        end
        else go ()
    | exception End_of_file ->
        close_in channel;
        0.
  in
  go ()

let stage name =
  Gc.minor ();
  Printf.printf "mem2 %-26s rss %7.1f MB\n%!" name (rss_mb ())

let model = { Message.id = "m"; providerID = "p"; variant = None }

let repeat_to bytes chunk =
  let buf = Buffer.create bytes in
  while Buffer.length buf < bytes do
    Buffer.add_string buf chunk
  done;
  Buffer.contents buf

let () =
  stage "baseline";
  (* 2MB single assistant text, short lines *)
  let text =
    repeat_to (2 * 1024 * 1024)
      "lorem ipsum dolor sit amet consectetur adipiscing elit sed do\n"
  in
  let session = Session.create_new () in
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build" ~model text));
  let tui =
    Tui.create ~agent:"build" ~model:"m" ~provider:"p"
      ~directory:"/tmp/proj" session
  in
  let state = Tui_app.create ~width:160 ~height:40 tui in
  let image = Tui_app.image_of_state state in
  ignore image;
  stage "2MB assistant rendered";
  (* render again: cache path *)
  ignore (Tui_app.image_of_state state);
  stage "2MB assistant re-rendered";
  (* 2MB single line, no newlines *)
  let session2 = Session.create_new () in
  ignore
    (Session.add_message session2
       (Message.assistant_text ~agent:"build" ~model
          (repeat_to (2 * 1024 * 1024) "word ")));
  let state2 =
    Tui_app.create ~width:160 ~height:40
      (Tui.create ~agent:"build" ~model:"m" ~provider:"p"
         ~directory:"/tmp/proj" session2)
  in
  ignore (Tui_app.image_of_state state2);
  stage "2MB one-line rendered";
  (* long session churn: 300 x 50KB, scroll top to bottom twice *)
  let session3 = Session.create_new () in
  for i = 1 to 300 do
    Session.add_user session3 (Printf.sprintf "q%d" i);
    ignore
      (Session.add_message session3
         (Message.assistant_text ~agent:"build" ~model
            (Printf.sprintf "## Reply %d\n\n%s" i
               (repeat_to (50 * 1024)
                  (Printf.sprintf "unique-%d lorem ipsum dolor sit amet\n" i)))))
  done;
  let state3 =
    Tui_app.create ~width:160 ~height:40
      (Tui.create ~agent:"build" ~model:"m" ~provider:"p"
         ~directory:"/tmp/proj" session3)
  in
  let scroll state key n =
    let rec go state n =
      if n = 0 then state
      else
        let state, _ = Tui_app.step_term_event state (`Key (key, [])) in
        ignore (Tui_app.image_of_state state);
        go state (n - 1)
    in
    go state n
  in
  let state3 = scroll state3 (`Page `Up) 60 in
  stage "300x50KB scrolled up";
  let state3 = scroll state3 (`Page `Down) 60 in
  stage "300x50KB scrolled down";
  let _state3 = scroll state3 (`Page `Up) 60 in
  stage "300x50KB scrolled up 2";
  (* dialog dim backdrop: frame output bytes, open + static frames *)
  let dialog_state, _ = Tui_app.dispatch_command state3 "model.list" in
  let diff = Tui_notty.create_frame_diff () in
  let emit state =
    let image = Tui_app.image_of_state state in
    Tui_notty.diff_frame_output diff ~width:160 ~height:40 image ~cursor:None
  in
  let before = emit state3 in
  let open_frame = emit dialog_state in
  let static1 = emit dialog_state in
  let static2 = emit dialog_state in
  Printf.printf
    "mem2 dialog frame bytes: base=%d open=%d static=%d static2=%d\n%!"
    (String.length before) (String.length open_frame)
    (String.length static1) (String.length static2);
  stage "dialog";
  assert (String.length static1 = 0);
  assert (String.length open_frame < 20000);
  let md_entries, md_bytes, md_cap =
    Tui_message.cache_stats Tui_message.markdown_line_cache
  in
  let msg_entries, msg_bytes, msg_cap =
    Tui_message.cache_stats Tui_message.message_cache
  in
  Printf.printf
    "mem2 caches: markdown %d entries %d/%d bytes; message %d entries \
     %d/%d bytes\n%!"
    md_entries md_bytes md_cap msg_entries msg_bytes msg_cap;
  assert (md_bytes <= md_cap);
  assert (msg_bytes <= msg_cap);
  assert (md_cap + msg_cap <= 32 * 1024 * 1024);
  assert (rss_mb () < 300.);
  print_endline "test_mem2 ok"
