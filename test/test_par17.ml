open Ocaml_opencode_lib

let () =
  let dir = Filename.temp_file "par17" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  (* pasted image path -> chip *)
  let png = Filename.concat dir "a.png" in
  let oc = open_out_bin png in
  output_string oc "\137PNG\r\n\026\nfake";
  close_out oc;
  (match Prompt_attach.resolve_pasted png with
   | Some [ Prompt_attach.File_data { uri; filename; _ } ] ->
       assert (filename = "a.png");
       assert (String.sub uri 0 22 = "data:image/png;base64,")
   | _ -> assert false);
  (* quoted + file:// + multi *)
  let pdf = Filename.concat dir "b.pdf" in
  let oc = open_out_bin pdf in
  output_string oc "%PDF-fake";
  close_out oc;
  (match Prompt_attach.resolve_pasted ("'" ^ png ^ "' " ^ pdf) with
   | Some [ _; _ ] -> ()
   | _ -> assert false);
  (match Prompt_attach.resolve_pasted ("file://" ^ png) with
   | Some [ _ ] -> ()
   | _ -> assert false);
  (* non-attachment stays text *)
  assert (Prompt_attach.resolve_pasted "hello world" = None);
  assert (Prompt_attach.resolve_pasted "https://example.com/a.png" = None);
  (* oversized rejected *)
  let big = Filename.concat dir "big.png" in
  let oc = open_out_bin big in
  seek_out oc (Prompt_attach.max_local_attachment_bytes + 1);
  output_char oc 'x';
  close_out oc;
  assert (Prompt_attach.resolve_pasted big = None);
  (* SVG folds as text *)
  let svg = Filename.concat dir "c.svg" in
  let oc = open_out svg in
  output_string oc "<svg/>";
  close_out oc;
  (match Prompt_attach.resolve_pasted svg with
   | Some [ Prompt_attach.Svg_text { filename; _ } ] ->
       assert (filename = "c.svg")
   | _ -> assert false);
  (* labels increment *)
  let input = Tui_input.create () in
  let label1 =
    Option.get (Prompt_attach.label_for input.Tui_input.files "data:image/png;base64,x")
  in
  assert (label1 = "[Image 1]");
  let input =
    Tui_input.insert_file_chip input ~uri:"data:image/png;base64,x"
      ~name:(Some "clipboard") ~path:None ~label:label1
  in
  assert (input.Tui_input.text = "[Image 1] ");
  let label2 =
    Option.get (Prompt_attach.label_for input.Tui_input.files "data:image/png;base64,y")
  in
  assert (label2 = "[Image 2]");
  (* submit carries files *)
  let input, action = Tui_input.step input Tui_input.Enter in
  ignore input;
  (match action with
   | Tui_input.Submit { files; _ } -> assert (List.length files = 1)
   | _ -> assert false);
  (* history persistence + self-heal *)
  let state_dir = Filename.concat dir "state" in
  Unix.mkdir state_dir 0o755;
  let entry : Tui_input.history_entry =
    {
      text = "hi [Image 1] ";
      mode = Tui_input.Normal;
      pasted = [];
      mentions = [];
      files =
        [
          {
            Tui_input.uri = "data:image/png;base64,x";
            name = Some "clipboard";
            path = None;
            label = "[Image 1]";
            start = 3;
            stop = 12;
          };
        ];
    }
  in
  let entries = Prompt_attach.append_history state_dir [] entry in
  assert (List.length entries = 1);
  (* duplicate suppressed *)
  let entries = Prompt_attach.append_history state_dir entries entry in
  assert (List.length entries = 1);
  (* corrupt line self-heals on load *)
  let path = Prompt_attach.history_path state_dir in
  let oc = open_out_gen [ Open_append ] 0o644 path in
  output_string oc "{corrupt\n";
  close_out oc;
  let loaded = Prompt_attach.load_history state_dir in
  assert (List.length loaded = 1);
  assert ((List.hd loaded).Tui_input.text = "hi [Image 1] ");
  assert (List.length (List.hd loaded).Tui_input.files = 1);
  let ic = open_in path in
  let healed = really_input_string ic (in_channel_length ic) in
  close_in ic;
  assert (not (String.length healed >= 8 && String.sub healed (String.length healed - 8) 8 = "{corrupt"));
  (* clipboard probe does not hang *)
  let t0 = Unix.gettimeofday () in
  ignore (Prompt_attach.read_clipboard ());
  assert (Unix.gettimeofday () -. t0 < 10.0);
  print_endline "test_par17 ok"
