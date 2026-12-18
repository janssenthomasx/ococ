open Ocaml_opencode_lib

let make_messages n =
  List.init n (fun i ->
      let text =
        String.concat "\n"
          (List.init 40 (fun j ->
               Printf.sprintf
                 "## Section %d.%d some **bold** text with `code` and a \
                  [link](https://example.com/%d) wrapping around the line \
                  for markdown parsing cost"
                 i j i))
      in
      Message.assistant ~id:(Printf.sprintf "msg-%d" i) ~time_created:1000L ~time_completed:2000L ~agent:"build"
        ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
        [ Message.Text { text; native = None } ])

let time label f =
  let t0 = Unix.gettimeofday () in
  let r = f () in
  Printf.printf "%s: %.1fms\n%!" label ((Unix.gettimeofday () -. t0) *. 1000.);
  r

let () =
  let messages = make_messages 200 in
  let render msgs =
    Tui_message.render_messages_window ~color:true ~width:120 ~height:40
      ~offset:None msgs
  in
  let total, _, window = time "first render" (fun () -> render messages) in
  Printf.printf "total=%d window=%d\n%!" total (List.length window);
  assert (List.length window = 40);
  let _ = time "same objects" (fun () -> render messages) in
  (* tab switch back after session reload: equal messages, new
     objects. The render cache must hit by content fingerprint,
     not re-render the whole history. *)
  let reloaded = make_messages 200 in
  let t0 = Unix.gettimeofday () in
  let total2, _, window2 = render reloaded in
  let reload_ms = (Unix.gettimeofday () -. t0) *. 1000. in
  Printf.printf "reloaded objects: %.1fms\n%!" reload_ms;
  assert (total2 = total);
  assert (window2 = window);
  assert (reload_ms < 25.);
  let _ = time "reloaded again" (fun () -> render reloaded) in
  print_endline "test_webtui ok"
