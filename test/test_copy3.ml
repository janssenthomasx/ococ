open Ocaml_opencode_lib

(* Clipboard copy: WSL mojibake + Cloud Shell no-copy.
   Original clipboard.ts writes all-available (host + terminal
   OSC 52), skipping host remotely. *)
let () =
  let emitted = ref [] in
  let ran = ref [] in
  let emit text = emitted := text :: !emitted in
  let run command text =
    ran := (command, text) :: !ran;
    true
  in
  let env_of pairs name = List.assoc_opt name pairs in
  (* WSL: clip.exe only (not xclip/wl-copy bridges), UTF-16LE+BOM
     payload, OSC 52 also emitted with UTF-8 base64. *)
  emitted := [];
  ran := [];
  let ok =
    Tui_effects.copy_to_clipboard ~emit ~run
      ~env:(env_of [ ("WSL_DISTRO_NAME", "Ubuntu") ])
      ~exists:(fun _ -> true)
      "你好 hi"
  in
  assert ok;
  assert (!emitted = [ Tui_effects.osc52 "你好 hi" ]);
  (match !ran with
   | [ ("clip.exe", payload) ] ->
       assert (payload = Tui_effects.utf16le_bom "你好 hi");
       (* BOM + 你 U+4F60 + 好 U+597D little-endian *)
       assert (String.sub payload 0 6 = "\xff\xfe\x60\x4f\x7d\x59")
   | _ -> assert false);
  (* Cloud Shell: xclip present but fails (no DISPLAY); OSC 52
     still emitted and copy reports success. *)
  emitted := [];
  ran := [];
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun command text ->
        ran := (command, text) :: !ran;
        false)
      ~env:(env_of []) ~exists:(fun _ -> true) "hello"
  in
  assert ok;
  assert (!emitted = [ "\027]52;c;aGVsbG8=\007" ]);
  (* wl-copy/xclip/xsel skipped without WAYLAND_DISPLAY/DISPLAY;
     pbcopy and clip.exe are tried and fail, copy still ok. *)
  assert (List.length !ran = 2);
  (* Remote SSH: host skipped, terminal only. *)
  emitted := [];
  ran := [];
  let ok =
    Tui_effects.copy_to_clipboard ~emit ~run
      ~env:(env_of [ ("SSH_TTY", "/dev/pts/0") ])
      ~exists:(fun _ -> true) "hello"
  in
  assert ok;
  assert (!ran = []);
  assert (!emitted = [ "\027]52;c;aGVsbG8=\007" ]);
  (* tmux: raw OSC 52 plus DCS passthrough (either may be the
     one the setup honors; see test_copyfix). *)
  emitted := [];
  let ok =
    Tui_effects.copy_to_clipboard ~emit ~run
      ~env:(env_of [ ("TMUX", "/tmp/tmux-1000/default,1,0") ])
      ~exists:(fun _ -> false) "hi"
  in
  assert ok;
  assert (
    !emitted
    = [ "\027]52;c;aGk=\007\027Ptmux;\027\027]52;c;aGk=\007\027\\" ]);
  (* NUL stripped before both routes; astral plane surrogate pair. *)
  assert (Tui_effects.utf16le_bom "😀" = "\xff\xfe\x3d\xd8\x00\xde");
  emitted := [];
  ran := [];
  let ok =
    Tui_effects.copy_to_clipboard ~emit ~run ~env:(env_of [])
      ~exists:(fun _ -> true) "a\000b"
  in
  assert ok;
  assert (!emitted = [ Tui_effects.osc52 "ab" ]);
  (match !ran with [ (_, "ab") ] -> () | _ -> assert false);
  print_endline "test_copy3 ok"
