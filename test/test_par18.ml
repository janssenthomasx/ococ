open Ocaml_opencode_lib

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub text i m = needle || go (i + 1))
  in
  m = 0 || go 0

let join lines = String.concat "\n" lines

let () =
  (* file headers are not diff rows *)
  let patch =
    "diff --git a/f.txt b/f.txt\nindex 123..456 100644\n--- a/f.txt\n\
     +++ b/f.txt\n@@ -1,3 +1,3 @@\n context\n-old\n+new\n tail\n"
  in
  let lines = Tui_message.diff_lines ~color:false ~width:60 patch in
  let text = join lines in
  assert (not (contains text "diff --git"));
  assert (not (contains text "index 123"));
  assert (not (contains text "--- a/f.txt"));
  assert (contains text "-old");
  assert (contains text "+new");
  (* blank context line inside a hunk is a row; trailing
     newline is not *)
  let patch = "@@ -1,3 +1,3 @@\n first\n\n last\n" in
  let lines = Tui_message.diff_lines ~color:false ~width:60 patch in
  assert (List.length lines = 4);
  (* split: added-only run leaves left column blank, context
     in both columns with own numbers *)
  let patch = "@@ -10,2 +20,3 @@\n ctx\n+added only\n tail" in
  let lines =
    Tui_message.diff_lines ~color:false ~view:Tui_message.Split
      ~width:80 patch
  in
  let text = join lines in
  assert (contains text "10  ctx");
  assert (contains text "20  ctx");
  assert (contains text "+added only");
  let added_row =
    List.find (fun line -> contains line "+added only") lines
  in
  (* right column: the + sits past the midpoint *)
  let plus = String.index added_row '+' in
  assert (plus >= 40);
  (* split: interleaved +/- run pairs by side *)
  let patch = "@@ -1,2 +1,2 @@\n+new first\n-old\n+new second" in
  let lines =
    Tui_message.diff_lines ~color:false ~view:Tui_message.Split
      ~width:80 patch
  in
  let text = join lines in
  assert (contains text "-old");
  assert (contains text "+new first");
  assert (contains text "+new second");
  (* config diffs.view reaches the edit tool block: unified
     forced at wide width stays one column *)
  let edit_patch = "@@ -1,1 +1,1 @@\n-old\n+new" in
  let part =
    Message.Tool
      {
        id = "t1";
        name = "edit";
        executed = None;
        native = None;
        time_created = 0L;
        time_ran = None;
        time_completed = None;
        state =
          Message.Completed
            {
              input = [ ("path", Message.String "a.txt") ];
              content = [];
              metadata =
                Some
                  [
                    ( "files",
                      Message.Array
                        [
                          Message.Object
                            [
                              ("relativePath", Message.String "a.txt");
                              ("patch", Message.String edit_patch);
                            ];
                        ] );
                  ];
            };
      }
  in
  let unified =
    Tui_message.tool_part_lines ~color:false
      ~diff_view:Tui_message.Unified ~width:160 part
  in
  let split =
    Tui_message.tool_part_lines ~color:false
      ~diff_view:Tui_message.Split ~width:160 part
  in
  assert (List.length unified > List.length split);
  print_endline "test_par18 ok"
