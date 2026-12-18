open Ocaml_opencode_lib

(* par41: prompt input / @ + slash completion / history vs original
   packages/tui/src/component/prompt/autocomplete.tsx,
   prompt/reference-completion.ts, prompt/parse.ts *)

let opt kind display value =
  Tui_input.completion_option ~kind ~display value

let options_of text candidates =
  let s = Tui_input.of_text text in
  let s = Tui_input.refresh_autocomplete s candidates in
  match s.autocomplete with
  | Some ac -> ac.options
  | None -> assert false

let values options =
  List.map (fun (o : Tui_input.completion_option) -> o.value) options

let () =
  let files =
    [
      opt Tui_input.OFile "lib/tui_input.ml" "lib/tui_input.ml";
      opt Tui_input.OFile "lib/tui_app.ml" "lib/tui_app.ml";
      opt Tui_input.OFile "README.md" "README.md";
      {
        (opt Tui_input.OFile "lib/" "lib/") with
        Tui_input.is_directory = true;
      };
    ]
  in
  let candidates =
    {
      Tui_input.no_candidates with
      files;
      agents = [ opt Tui_input.OAgent "@explore" "explore" ];
      skills = [ opt Tui_input.OSkill "@review" "review" ];
      references =
        [
          {
            (opt Tui_input.OReference "@docs" "docs") with
            Tui_input.is_directory = true;
            description = Some " /srv/docs";
          };
        ];
    }
  in
  (* @file options are filtered/ranked by the query (file.find
     limit 20), not the whole walked index *)
  let opts = options_of "@tui_in" candidates in
  assert (List.hd (values opts) = "lib/tui_input.ml");
  assert (not (List.mem "README.md" (values opts)));
  let opts = options_of "@zzzzqq" candidates in
  assert (values opts = []);
  (* empty query: non-files first, files capped at 20 *)
  let many =
    {
      candidates with
      files =
        List.init 30 (fun i ->
            opt Tui_input.OFile
              (Printf.sprintf "f%02d.ml" i)
              (Printf.sprintf "f%02d.ml" i));
    }
  in
  let opts = options_of "@" many in
  assert (List.length opts = 3 + 20);
  assert ((List.hd opts).value = "review");
  (* #line-range: search base strips it, selected file carries it *)
  let opts = options_of "@tui_input#12-20" candidates in
  assert (List.hd (values opts) = "lib/tui_input.ml#12-20");
  let opts = options_of "@tui_input#" candidates in
  assert (List.hd (values opts) = "lib/tui_input.ml");
  let opts = options_of "@lib#3" candidates in
  assert (List.mem "lib/" (values opts));
  (* exact @alias lists only the reference *)
  let opts = options_of "@docs" candidates in
  assert (values opts = [ "docs" ]);
  (* nested @alias/ lists direct entries inside, leaf substring *)
  let nested_candidates =
    {
      candidates with
      files =
        files
        @ [
            opt Tui_input.OReference "docs/guide.md" "docs/guide.md";
            opt Tui_input.OReference "docs/deep/x.md" "docs/deep/x.md";
            {
              (opt Tui_input.OReference "docs/deep/" "docs/deep/") with
              Tui_input.is_directory = true;
            };
          ];
    }
  in
  let opts = options_of "@docs/" nested_candidates in
  assert (values opts = [ "docs/guide.md"; "docs/deep/" ]);
  let opts = options_of "@docs/gui" nested_candidates in
  assert (values opts = [ "docs/guide.md" ]);
  let opts = options_of "@docs/deep/" nested_candidates in
  assert (values opts = [ "docs/deep/x.md" ]);
  (* reference entries never leak into the project listing *)
  let opts = options_of "@guide" nested_candidates in
  assert (not (List.mem "docs/guide.md" (values opts)));
  (* selecting a nested file inserts the alias path *)
  let s = Tui_input.of_text "@docs/gui" in
  let s = Tui_input.refresh_autocomplete s nested_candidates in
  let s, _ = Tui_input.step s Tui_input.Enter in
  assert (s.text = "@docs/guide.md ");
  assert (List.length s.mentions = 1);
  (* directory tab-complete: backslash becomes slash *)
  let dir_candidates =
    {
      Tui_input.no_candidates with
      files =
        [
          {
            (opt Tui_input.OFile "lib\\" "lib\\") with
            Tui_input.is_directory = true;
          };
        ];
    }
  in
  let s = Tui_input.of_text "@lib" in
  let s = Tui_input.refresh_autocomplete s dir_candidates in
  let s, _ = Tui_input.step s Tui_input.Tab in
  assert (s.text = "@lib/");
  (* slash filter: target carries the / prefix, alias row shows
     the matched alias; description matches for commands only *)
  let commands =
    [
      {
        (opt Tui_input.OCommand "/exit      " "exit") with
        Tui_input.aliases = [ "quit"; "q" ];
        description = Some "close OpenCode";
      };
      {
        (opt Tui_input.OCommand "/editor    " "editor") with
        description = Some "compose in your external editor";
      };
    ]
  in
  let cmd_candidates = { Tui_input.no_candidates with commands } in
  let opts = options_of "/quit" cmd_candidates in
  assert ((List.hd opts).value = "exit");
  assert (String.trim (List.hd opts).display = "/quit");
  let opts = options_of "/compose" cmd_candidates in
  assert (values opts = [ "editor" ]);
  (* insertSlash deletes from buffer start, not line start *)
  let s = Tui_input.of_text "junk\n/mo" in
  let s =
    {
      s with
      Tui_input.autocomplete =
        Some
          {
            Tui_input.mode = Tui_input.Command;
            index = 5;
            query = "mo";
            options =
              [
                {
                  (opt Tui_input.OCommand "/model" "model") with
                  Tui_input.takes_arguments = true;
                };
              ];
            selected = 0;
          };
    }
  in
  let s, _ = Tui_input.step s Tui_input.Enter in
  assert (s.text = "/model ");
  (* history: edited recalled entry refuses to move; draft restored *)
  let entry text =
    {
      Tui_input.text;
      mode = Tui_input.Normal;
      pasted = [];
      mentions = [];
      files = [];
    }
  in
  let s =
    Tui_input.create ~history:[ entry "one"; entry "two" ] ()
  in
  let s = { s with Tui_input.text = "draft"; cursor = 0 } in
  let s = fst (Tui_input.step s Tui_input.Up) in
  assert (s.text = "two" && s.cursor = 0);
  let s = fst (Tui_input.step s Tui_input.Up) in
  assert (s.text = "one");
  let s = { s with Tui_input.text = "one edited"; cursor = 0 } in
  let s = fst (Tui_input.step s Tui_input.Up) in
  assert (s.text = "one edited");
  let s = { s with Tui_input.text = "one"; cursor = 3 } in
  let s = fst (Tui_input.step s Tui_input.Down) in
  assert (s.text = "two");
  let s = { s with Tui_input.cursor = 3 } in
  let s = fst (Tui_input.step s Tui_input.Down) in
  assert (s.text = "draft");
  print_endline "test_par41 ok"
