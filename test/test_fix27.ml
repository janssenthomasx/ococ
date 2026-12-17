(* Batch27 fix27 regressions for the census9 full-run failures:
   - prompt.footer.status/file inline slots share the footer row
     and must survive truncation (they were appended past the
     full-width footer line and truncated away).
   - TUI plugin host line reads are deadline-bounded, so a hung
     host cannot block load/request forever (test_tui18 hang). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("fix27: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let () =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock One"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let screens =
    {
      Tui_screens.default_data with
      plugin_slot_texts =
        [
          ("append", "prompt.footer.status", "PROMPT-STATUS");
          ("append", "prompt.footer.file", "PROMPT-FILE");
        ];
    }
  in
  let state = Tui_app.create ~width:160 ~height:40 ~screens tui in
  let screen =
    Tui_app.render_lines ~color:false ~width:160 ~height:40 state
    |> String.concat "\n"
  in
  check "footer status slot visible" (contains screen "PROMPT-STATUS");
  check "footer file slot visible" (contains screen "PROMPT-FILE");
  (* host read deadline: silent pipe returns None promptly *)
  let read_fd, write_fd = Unix.pipe () in
  let ic = Unix.in_channel_of_descr read_fd in
  let started = Unix.gettimeofday () in
  let line =
    Tui_plugin_js.host_read_line ~timeout_s:0.2 ic (ref "") (ref [])
  in
  check "host read times out" (line = None);
  check "host read deadline prompt"
    (Unix.gettimeofday () -. started < 2.0);
  (* data still reads through *)
  ignore (Unix.write write_fd (Bytes.of_string "hello\n") 0 6);
  check "host read line"
    (Tui_plugin_js.host_read_line ~timeout_s:2. ic (ref "") (ref [])
     = Some "hello");
  Unix.close write_fd;
  Unix.close read_fd;
  print_endline "test_fix27 ok"
