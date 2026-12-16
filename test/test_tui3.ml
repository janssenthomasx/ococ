(* TUI remaining surfaces: backdrop dimming (ui/dialog.tsx
   rgba(0,0,0,150)), session transcript scrollbar
   (routes/session/index.tsx), legacy footers for help /
   highlights / image / error, and the location-switched /
   skill / shell Session.Message variants (schema
   session-message.ts) through JSON, TUI lines and llm text. *)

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

let find_line lines needle =
  List.find_opt (fun line -> contains line needle) lines

let () =
  (* --- backdrop dimming --- *)
  assert (Tui_pixel.backdrop_alpha = 150);
  assert (Tui_pixel.dim_channel 255 = 105);
  assert (Tui_pixel.dim_channel 0 = 0);
  let dimmed =
    Tui_pixel.dim_color { Tui_theme.r = 200; g = 100; b = 50; a = 255 }
  in
  assert (dimmed = { Tui_theme.r = 82; g = 41; b = 20; a = 255 });
  let line = "\027[38;2;200;100;50mhi\027[48;2;255;255;255m \027[0m" in
  assert (
    Tui_notty.dim_line line
    = "\027[38;2;82;41;20mhi\027[48;2;105;105;105m \027[0m");
  assert (Tui_notty.dim_line "plain" = "plain");

  (* --- scrollbar geometry --- *)
  assert (
    Tui_pixel.scrollbar_geometry ~height:10 ~total:100 ~view:10 ~offset:0
    = (0, 1));
  assert (
    Tui_pixel.scrollbar_geometry ~height:10 ~total:100 ~view:10 ~offset:90
    = (9, 1));
  assert (
    Tui_pixel.scrollbar_geometry ~height:10 ~total:20 ~view:10 ~offset:10
    = (5, 5));
  assert (
    Tui_pixel.scrollbar_geometry ~height:10 ~total:10 ~view:10 ~offset:0
    = (0, 10));
  let bar =
    Tui_pixel.scrollbar_image ~theme ~height:10 ~total:100 ~view:10
      ~offset:90
  in
  assert (Notty.I.width bar = 1 && Notty.I.height bar = 10);
  let bar_lines = lines_of ~width:1 ~height:10 bar in
  assert (contains (List.nth bar_lines 9) "█");
  assert (not (contains (List.nth bar_lines 0) "█"));

  (* --- legacy help: ok button, no band ok/enter --- *)
  let img =
    Tui_pixel.help_image ~new_designs:false ~theme ~width:80 ~height:24
      "ctrl+p"
  in
  let text = render ~width:80 ~height:24 img in
  assert (contains text "Help");
  assert (contains text "ok");
  assert (not (contains text "ok enter"));
  let img =
    Tui_pixel.help_image ~new_designs:true ~theme ~width:80 ~height:24
      "ctrl+p"
  in
  assert (contains (render ~width:80 ~height:24 img) "ok enter");

  (* --- legacy highlights: scroll hint + ok button --- *)
  let items =
    [
      {
        Tui_screens.highlight_title = "Faster";
        body = "Use `run` now";
      };
    ]
  in
  let img =
    Tui_pixel.highlights_image ~new_designs:false ~theme ~width:80
      ~height:30 ~version:"2.5.1" items
  in
  let text = render ~width:80 ~height:30 img in
  assert (contains text "What's new in 2.5.1");
  assert (contains text "scroll ↑/↓");
  assert (contains text "ok");
  assert (not (contains text "ok enter"));

  (* --- legacy image: previous / mention / next --- *)
  let images =
    [
      { Tui_screens.uri = "media:deadbeef"; mention = Some "@a.png" };
      { Tui_screens.uri = "media:cafef00d"; mention = Some "@b.png" };
    ]
  in
  let img =
    Tui_pixel.image_preview_image ~new_designs:false ~theme ~width:80
      ~height:30 ~failed:true ~index:0 images
  in
  let text = render ~width:80 ~height:30 img in
  assert (contains text "← previous");
  assert (contains text "next →");
  assert (contains text "No preview");
  assert (not (contains text "previous ←"));

  (* --- legacy error: actions secondary, scroll primary --- *)
  let details =
    {
      Tui_screens.error_title = "Boom";
      error = "something failed";
      source = None;
      context = None;
      diagnostic_ref = Some "ref-1";
    }
  in
  let img =
    Tui_pixel.error_image ~new_designs:false ~theme ~width:80 ~height:30
      ~copied:false details
  in
  let lines = lines_of ~width:80 ~height:30 img in
  let footer = Option.get (find_line lines "scroll") in
  assert (contains footer "investigate i");
  assert (contains footer "copy details c");
  assert (contains footer "scroll ↑/↓");
  (* investigate left of scroll *)
  let idx needle =
    let rec go i =
      if String.sub footer i (String.length needle) = needle then i
      else go (i + 1)
    in
    go 0
  in
  assert (idx "investigate" < idx "scroll");

  (* --- message variants: JSON round trip --- *)
  let roundtrip message =
    let json = Message_json.to_json message in
    match Message_json.of_json json with
    | Ok parsed ->
        assert (Message_json.to_json parsed = json);
        parsed
    | Error e -> failwith e
  in
  let moved =
    Message.location_switched
      ~projectID:"proj_1" ~subpath:"src"
      ~previous:
        ( { Message.directory = "/old"; workspaceID = None },
          None,
          None )
      { Message.directory = "/new"; workspaceID = Some "ws_1" }
  in
  assert (Message.type_name moved = "location-switched");
  ignore (roundtrip moved);
  let skill =
    Message.skill ~skill:"skl_1" ~name:"review" "Review carefully."
  in
  assert (Message.type_name skill = "skill");
  ignore (roundtrip skill);
  let shell =
    Message.shell ~shellID:"sh_1" ~command:"ls" ~status:"exited"
      ~exit:0.
      ~output:
        {
          Message.output = "a.ml";
          cursor = 4;
          size = 4;
          truncated = false;
        }
      ~time_completed:123L ()
  in
  assert (Message.type_name shell = "shell");
  ignore (roundtrip shell);
  (* invalid shell status rejected *)
  (match
     Message_json.of_json
       (Message.Object
          [
            ("id", Message.String "msg_x");
            ("time", Message.Object [ ("created", Message.Int 1) ]);
            ("type", Message.String "shell");
            ("shellID", Message.String "sh_1");
            ("command", Message.String "ls");
            ("status", Message.String "bogus");
          ])
   with
   | Error _ -> ()
   | Ok _ -> assert false);

  (* --- llm user text (to-llm-message.ts) --- *)
  assert (
    Message.llm_user_text moved
    = Some "The working directory has been changed to /new.");
  assert (Message.llm_user_text skill = Some "Review carefully.");
  assert (
    Message.llm_user_text shell
    = Some
        "The following shell command was executed by the user:\n\n\
         Command:\nls\n\nOutput:\na.ml");
  let background_shell =
    Message.shell
      ~metadata:[ ("background", Message.Bool true) ]
      ~shellID:"sh_2" ~command:"sleep 1" ~status:"running" ()
  in
  assert (Message.llm_user_text background_shell = None);

  (* --- TUI lines --- *)
  let lines =
    Tui_message.message_lines ~color:false ~theme ~width:80 moved
  in
  assert (
    List.exists (fun l -> contains l "↳ Moved to /new") lines);
  let lines =
    Tui_message.message_lines ~color:false ~theme ~width:80 skill
  in
  assert (List.exists (fun l -> contains l "Skill review") lines);
  let lines =
    Tui_message.message_lines ~color:false ~theme ~width:80 shell
  in
  assert (List.exists (fun l -> contains l "$ ls") lines);
  assert (List.exists (fun l -> contains l "a.ml") lines);
  let killed =
    Message.shell ~shellID:"sh_3" ~command:"sleep 9" ~status:"killed" ()
  in
  let lines =
    Tui_message.message_lines ~color:false ~theme ~width:80 killed
  in
  assert (List.exists (fun l -> contains l "Command cancelled") lines);

  print_endline "test_tui3 ok"
