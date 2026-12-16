(* Remaining panels on the cell-exact layer (lib/tui_pixel.ml):
   help/status/debug/usage/highlights/shell/error dialog geometry,
   footer bands, scroll windows, highlights code-span coloring. *)

open Ocaml_opencode_lib

let theme = Tui_theme.default

let render ~width ~height img =
  Tui_notty.render_to_string ~width ~height img

let lines_of ~width ~height img =
  render ~width ~height img |> String.split_on_char '\n'

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let col_of line needle =
  let rec go i =
    if i + String.length needle > String.length line then -1
    else if String.sub line i (String.length needle) = needle then
      Tui.text_width (String.sub line 0 i)
    else go (i + 1)
  in
  go 0

let find_line lines needle = List.find_opt (fun line -> contains line needle) lines

let row_of lines needle =
  let rec go i = function
    | [] -> -1
    | line :: rest -> if contains line needle then i else go (i + 1) rest
  in
  go 0 lines

let fg_seq (c : Tui_theme.color) =
  Printf.sprintf "38;2;%d;%d;%d" c.r c.g c.b

let bg_seq (c : Tui_theme.color) =
  Printf.sprintf "48;2;%d;%d;%d" c.r c.g c.b

let () =
  (* --- help: medium 60 in 80 -> box 10..70, inset col 13,
         topGap ceil(24/4)=6, header row 7 --- *)
  let img = Tui_pixel.help_image ~theme ~width:80 ~height:24 "ctrl+p" in
  assert (Notty.I.width img = 80 && Notty.I.height img = 24);
  let lines = lines_of ~width:80 ~height:24 img in
  assert (row_of lines "Help" = 7);
  assert (col_of (List.nth lines 7) "Help" = 13);
  (* close label esc/enter flush at inner right edge 67 *)
  assert (col_of (List.nth lines 7) "esc/enter" = 67 - 9);
  assert (contains (render ~width:80 ~height:24 img) "Press ctrl+p");
  assert (contains (render ~width:80 ~height:24 img) "any context.");
  let footer = Option.get (find_line lines "ok") in
  assert (contains footer "enter");
  assert (col_of footer "enter" + 5 <= 67);

  (* base cells outside the box survive the overlay *)
  let base =
    Notty.I.vcat
      (List.init 24 (fun _ ->
           Notty.I.string Notty.A.empty (String.make 80 'x')))
  in
  let img = Tui_pixel.help_image ~base ~theme ~width:80 ~height:24 "ctrl+p" in
  let lines = lines_of ~width:80 ~height:24 img in
  assert (String.sub (List.nth lines 0) 0 5 = "xxxxx");
  assert (contains (List.nth lines 7) "Help");

  (* --- status: bullet col 13, name col 15, detail after name --- *)
  let servers : Tui_dialogs.mcp_server list =
    [
      { name = "alpha"; status = "connected"; error = None; integration_id = None };
      { name = "beta"; status = "failed"; error = Some "boom"; integration_id = None };
      { name = "gamma"; status = "needs_auth"; error = Some "login"; integration_id = Some "g" };
      { name = "delta"; status = "disabled"; error = None; integration_id = None };
    ]
  in
  let img = Tui_pixel.status_image ~theme ~width:80 ~height:24 servers in
  let text = render ~width:80 ~height:24 img in
  let lines = lines_of ~width:80 ~height:24 img in
  assert (contains text "4 MCP servers");
  let alpha = Option.get (find_line lines "alpha") in
  assert (col_of alpha "•" = 13);
  assert (col_of alpha "alpha" = 15);
  assert (contains alpha "Connected");
  assert (contains text "beta boom");
  assert (contains text "Needs authentication: login");
  assert (contains text "Disabled in configuration");
  let img = Tui_pixel.status_image ~theme ~width:80 ~height:24 [] in
  assert (contains (render ~width:80 ~height:24 img) "No MCP servers");
  let img =
    Tui_pixel.status_image ~theme ~width:80 ~height:24 [ List.hd servers ]
  in
  assert (contains (render ~width:80 ~height:24 img) "1 MCP server");
  assert (not (contains (render ~width:80 ~height:24 img) "1 MCP servers"));

  (* --- debug: large 88 in 100 -> box 6..94, inset col 9,
         description under title, label 10 + gap, value col 20 --- *)
  let entries =
    Tui_dialogs.debug_entries ~version:"2.5.1" ~channel:"latest"
      ~date:"2026-12-17T00:00:00.000Z" ~os:"linux" ~terminal:"xterm"
      ~session_id:(Some "ses_123") ~model:(Some "opencode/model")
  in
  let img =
    Tui_pixel.debug_image ~theme ~width:100 ~height:30 ~copied:false entries
  in
  let lines = lines_of ~width:100 ~height:30 img in
  let title_row = row_of lines "Debug" in
  assert (col_of (List.nth lines title_row) "Debug" = 9);
  assert (contains (List.nth lines (title_row + 1)) "Share this when reporting");
  let version = Option.get (find_line lines "Version") in
  assert (col_of version "Version" = 9);
  assert (col_of version "2.5.1 (latest)" = 20);
  assert (contains (render ~width:100 ~height:30 img) "ses_123");
  let footer = Option.get (find_line lines "copy") in
  assert (contains footer " c");
  let img =
    Tui_pixel.debug_image ~theme ~width:100 ~height:30 ~copied:true entries
  in
  assert (contains (render ~width:100 ~height:30 img) "✓ copied");

  (* --- usage: loading / signed-out / rows --- *)
  let img = Tui_pixel.usage_image ~theme ~width:80 ~height:24 [ "Loading…" ] in
  assert (contains (render ~width:80 ~height:24 img) "Loading…");
  assert (contains (render ~width:80 ~height:24 img) "Usage");
  let img =
    Tui_pixel.usage_image ~theme ~width:80 ~height:24
      [
        "Workspace: acme";
        "OpenCode Go";
        "5-hour  resets soon  42% used";
        "Console limits";
        "Some Model  $3.00 left";
      ]
  in
  let text = render ~width:80 ~height:24 img in
  assert (contains text "Workspace: acme");
  assert (contains text "42% used");
  assert (contains text "Some Model");

  (* --- highlights: centered, bleed band, code spans in base --- *)
  let items : Tui_screens.highlight list =
    [
      {
        highlight_title = "Faster startup";
        body = "Run `frobnicate --fast` to enable the new cache today.";
      };
      {
        highlight_title = "Second item";
        body = "Plain description without any code span at all here.";
      };
    ]
  in
  let img =
    Tui_pixel.highlights_image ~theme ~width:80 ~height:40 ~version:"2.5.1"
      items
  in
  let text = render ~width:80 ~height:40 img in
  let lines = lines_of ~width:80 ~height:40 img in
  assert (contains text "What's new in 2.5.1");
  assert (contains text "Faster startup");
  assert (contains text "frobnicate --fast");
  assert (not (contains text "`"));
  assert (row_of lines "Second item" > row_of lines "Faster startup" + 1);
  let footer = Option.get (find_line lines "ok") in
  assert (contains footer "enter");
  (* code span colored text.base, description text.muted *)
  let ansi =
    Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:80 ~height:40 img
  in
  assert (contains ansi (fg_seq theme.text_base));
  assert (contains ansi (fg_seq theme.text_muted));
  assert (contains ansi (bg_seq theme.background_raised_high));
  (* scroll offset moves the window *)
  let many =
    List.init 30 (fun i ->
        {
          Tui_screens.highlight_title = Printf.sprintf "Item %02d" i;
          body = "body";
        })
  in
  let img =
    Tui_pixel.highlights_image ~theme ~width:80 ~height:24 ~offset:10
      ~version:"2.5.1" many
  in
  let text = render ~width:80 ~height:24 img in
  assert (not (contains text "Item 00"));

  (* --- shell: xlarge centered, status in header, footer --- *)
  let view : Tui_screens.shell_view =
    {
      shell_command = "make test";
      shell_status = Tui_screens.Shell_exited (Some 0);
      shell_output = Some "line one\nline two\n";
      shell_omitted = true;
      shell_error = None;
    }
  in
  let img =
    Tui_pixel.shell_image ~theme ~width:120 ~height:40 ~copied:None view
  in
  let text = render ~width:120 ~height:40 img in
  let lines = lines_of ~width:120 ~height:40 img in
  let header = Option.get (find_line lines "Shell output") in
  assert (contains header "Exited · code 0");
  assert (contains header "esc");
  assert (col_of header "Shell output" = 5);
  assert (contains text "make test");
  assert (contains text "Earlier output omitted");
  assert (contains text "line one");
  assert (contains text "line two");
  let footer = Option.get (find_line lines "follow") in
  assert (contains footer "end");
  assert (contains footer "copy command");
  assert (contains footer "copy output");
  let img =
    Tui_pixel.shell_image ~theme ~width:120 ~height:40
      ~copied:(Some Tui_screens.Shell_copy_output) view
  in
  assert (contains (render ~width:120 ~height:40 img) "✓ copied");
  let img =
    Tui_pixel.shell_image ~theme ~width:120 ~height:40 ~copied:None
      { view with shell_output = None; shell_omitted = false }
  in
  assert (contains (render ~width:120 ~height:40 img) "Loading output…");
  let img =
    Tui_pixel.shell_image ~theme ~width:120 ~height:40 ~copied:None
      {
        view with
        shell_output = Some "";
        shell_error = Some "Unable to read shell output. Retrying…";
      }
  in
  let text = render ~width:120 ~height:40 img in
  assert (contains text "No captured output.");
  assert (contains text "Retrying…");

  (* --- error: source under title, reference, footer --- *)
  let details : Tui_screens.error_details =
    {
      error_title = "Provider failed";
      source = Some "/home/user/project/opencode.json";
      error = "first line\nsecond line";
      context = None;
      diagnostic_ref = Some "ref-123";
    }
  in
  let img =
    Tui_pixel.error_image ~theme ~width:80 ~height:24 ~copied:false details
  in
  let text = render ~width:80 ~height:24 img in
  let lines = lines_of ~width:80 ~height:24 img in
  let title_row = row_of lines "Provider failed" in
  assert (contains (List.nth lines (title_row + 1)) "opencode.json");
  assert (contains text "first line");
  assert (contains text "second line");
  assert (contains text "Reference: ref-123");
  let footer = Option.get (find_line lines "investigate") in
  assert (contains footer "copy details");
  let img =
    Tui_pixel.error_image ~theme ~width:80 ~height:24 ~copied:true details
  in
  assert (contains (render ~width:80 ~height:24 img) "✓ copied");

  print_endline "test_tui_panels2 ok"
