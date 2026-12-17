open Ocaml_opencode_lib
(* Malformed UTF-8 crash: streamed Chinese text cut mid-codepoint
   reached Notty.I.string as a lone lead byte ("\230") and raised
   Invalid_argument, killing the TUI. *)

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let fffd = "\239\191\189"

let () =
  (* crash repro: lone lead byte, truncated sequences *)
  let img = Tui_notty.image_of_line "\230" in
  let text = Tui_notty.render_to_string ~width:10 ~height:1 img in
  assert_true "lone lead renders" (String.length text >= 0);
  let img = Tui_notty.image_of_line "abc\230\150" in
  ignore (Tui_notty.render_to_string ~width:10 ~height:1 img);
  let img = Tui_notty.image_of_line "\230\150\135\230" in
  ignore (Tui_notty.render_to_string ~width:10 ~height:1 img);
  (* sanitize: truncated tail dropped, invalid byte replaced *)
  let plain, _ = Tui_notty.sanitize_segment ~col:0 "abc\230" in
  assert_true "truncated tail dropped" (plain = "abc");
  let plain, _ = Tui_notty.sanitize_segment ~col:0 "abc\230\150" in
  assert_true "truncated 2/3 dropped" (plain = "abc");
  let plain, _ = Tui_notty.sanitize_segment ~col:0 "a\255b" in
  assert_true "invalid replaced" (plain = "a" ^ fffd ^ "b");
  let plain, _ = Tui_notty.sanitize_segment ~col:0 "a\128b" in
  assert_true "stray continuation replaced" (plain = "a" ^ fffd ^ "b");
  let plain, _ =
    Tui_notty.sanitize_segment ~col:0 "\230\150\135\229\173\151"
  in
  assert_true "valid chinese kept"
    (plain = "\230\150\135\229\173\151");
  (* overlong, surrogate CESU, above U+10FFFF all replaced *)
  assert_true "overlong" (Tui_util.utf8_sanitize "\192\175" = fffd ^ fffd);
  assert_true "cesu surrogate"
    (Tui_util.utf8_sanitize "\237\160\189" = fffd ^ fffd ^ fffd);
  assert_true "too large"
    (Tui_util.utf8_sanitize "\244\144\128\128" = fffd ^ fffd ^ fffd ^ fffd);
  assert_true "genuine fffd kept" (Tui_util.utf8_sanitize fffd = fffd);
  assert_true "emoji kept"
    (Tui_util.utf8_sanitize "\240\159\152\128" = "\240\159\152\128");
  (* width/truncate never emit half a character *)
  let wide = "\230\150\135\229\173\151\230\150\135" in
  assert_true "width chinese" (Tui.text_width wide = 6);
  assert_true "width lone lead" (Tui.text_width "\230" = 1);
  let cut = Tui.truncate 3 wide in
  assert_true "truncate by width" (cut = "\230\150\135");
  let cut = Tui_util.take_width "ab\230\150\135\229\173\151" 3 in
  assert_true "take_width cuts whole" (cut = "ab");
  assert_true "graphemes legalize"
    (Tui_util.graphemes "a\230b" = [ "a"; fffd; "b" ]);
  (* codepoint prefix / byte budget *)
  assert_true "prefix codepoints"
    (Tui_util.utf8_prefix wide 2 = "\230\150\135\229\173\151");
  assert_true "prefix length" (Tui_util.utf8_length wide = 3);
  assert_true "byte prefix boundary"
    (Tui_util.utf8_byte_prefix wide 4 = "\230\150\135");
  assert_true "byte prefix exact"
    (Tui_util.utf8_byte_prefix wide 6 = "\230\150\135\229\173\151");
  (* streaming: every byte-split of a Chinese sentence renders *)
  let sentence = "\230\150\135\229\173\151\230\181\139\232\175\149abc" in
  for split = 0 to String.length sentence do
    let partial = String.sub sentence 0 split in
    let img = Tui_notty.image_of_line partial in
    ignore (Tui_notty.render_to_string ~width:40 ~height:1 img)
  done;
  (* JSON surrogate pair combines; lone surrogate is U+FFFD *)
  (match Stream.Json.parse_opt "\"\\ud83d\\ude00\"" with
   | Some (Message.String s) ->
       assert_true "surrogate pair" (s = "\240\159\152\128")
   | _ -> failwith "surrogate pair parse");
  (match Stream.Json.parse_opt "\"\\ud83dx\"" with
   | Some (Message.String s) -> assert_true "lone surrogate" (s = fffd ^ "x")
   | _ -> failwith "lone surrogate parse");
  print_endline "test_utf8 ok"
