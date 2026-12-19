(* memfix regression: send-prompt segfault / memory peak.
   - Paragraph reflow (par101) must hit the bounded line cache:
     re-rendering a completed multi-paragraph transcript frame
     after frame must not allocate tens of MB per frame (pre-fix
     ~37 MB/frame for case A, ~36 MB/frame for case C).
   - Transcript projection (par65) must not recurse with history
     length: a very long history renders without stack overflow
     (pre-fix build_nodes overflowed at 200k entries).
   - Heap must not grow linearly across repeated renders. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_memfix: " ^ name)

let heap_words () =
  Gc.full_major ();
  (Gc.stat ()).Gc.heap_words

let bench name ~frames text =
  (* warm caches, then measure steady state *)
  ignore (Tui_message.markdown_lines ~width:80 text);
  let a0 = Gc.allocated_bytes () in
  let total = ref 0 in
  for _ = 1 to frames do
    let lines = Tui_message.markdown_lines ~width:80 text in
    total := !total + List.length lines
  done;
  let alloc = (Gc.allocated_bytes () -. a0) /. 1048576.0 in
  let per_frame = alloc /. float_of_int frames in
  Printf.printf "%s: lines/frame=%d alloc/frame=%.2fMB\n%!" name
    (!total / frames) per_frame;
  per_frame

let line i =
  Printf.sprintf
    "Line %d of the answer with **bold** and `code` and plain words \
     flowing onward here."
    i

let () =
  let para_text =
    List.init 100 (fun p ->
        String.concat "\n" (List.init 8 (fun i -> line (p * 8 + i))))
    |> String.concat "\n\n"
  in
  let giant_text = List.init 800 (fun i -> line i) |> String.concat "\n" in
  let fence_text =
    "```ocaml\n"
    ^ (List.init 800 (fun i ->
           Printf.sprintf "let value_%d = compute_something %d (* note *)" i
             i)
       |> String.concat "\n")
    ^ "\n```"
  in
  check "paragraphs cached" (bench "A paragraphs" ~frames:50 para_text < 4.0);
  check "giant paragraph cached"
    (bench "C giant-para" ~frames:50 giant_text < 4.0);
  check "fence bounded" (bench "D fence" ~frames:50 fence_text < 16.0);
  (* heap does not grow linearly across frames *)
  let before = heap_words () in
  for _ = 1 to 50 do
    ignore (Tui_message.markdown_lines ~width:80 para_text)
  done;
  let after = heap_words () in
  Printf.printf "heap words before=%d after=%d\n%!" before after;
  check "heap stable" (after < before + 2_000_000);
  (* long history projection: no stack overflow, bounded alloc *)
  let model = { Message.id = "only"; providerID = "custom"; variant = None } in
  let messages =
    List.init 60000 (fun i ->
        if i mod 2 = 0 then Message.user (Printf.sprintf "question %d" i)
        else
          Message.assistant ~agent:"build" ~model ~finish:"stop"
            ~time_completed:1100L
            [
              Message.Text
                { text = "answer paragraph line one\nline two soft wrap";
                  native = None };
              Message.Reasoning
                { text = "thinking step by step";
                  native = None;
                  time_created = Some 1000L;
                  time_completed = Some 1050L };
            ])
  in
  let total, _, visible =
    Tui_message.render_messages_window ~width:80 ~height:40 ~offset:None
      messages
  in
  Printf.printf "60k-history total=%d visible=%d\n%!" total
    (List.length visible);
  check "60k history renders" (total > 60000 && List.length visible <= 40);
  let a0 = Gc.allocated_bytes () in
  for _ = 1 to 20 do
    ignore
      (Tui_message.render_messages_window ~width:80 ~height:40 ~offset:None
         messages)
  done;
  let per_frame =
    (Gc.allocated_bytes () -. a0) /. 1048576.0 /. 20.0
  in
  Printf.printf "60k-history window alloc/frame=%.2fMB\n%!" per_frame;
  (* pre-fix cache thrash measured 862MB/frame here *)
  check "60k history alloc bounded" (per_frame < 24.0);
  print_endline "test_memfix ok"
