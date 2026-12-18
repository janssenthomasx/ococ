open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let join lines = String.concat "\n" lines
let md ?(width = 57) text =
  Tui_message.markdown_lines ~color:false ~width text

let check name cond =
  if not cond then failwith ("check failed: " ^ name)

let () =
  (* U.4c table fixture: grid, cellPaddingX 1, right alignment,
     columns share the full width *)
  let table =
    md
      "Sizes:\n\n| Name | Size | Note |\n| --- | ---: | --- |\n\
       | alpha | 1 | first row |\n| beta | 22 | `code` cell |\n\n\
       After the table."
  in
  check "table top"
    (List.mem "┌─────────────────┬────────────────┬────────────────────┐" table);
  check "table header"
    (List.mem "│ Name            │           Size │ Note               │" table);
  check "table row1"
    (List.mem "│ alpha           │              1 │ first row          │" table);
  check "table row2"
    (List.mem "│ beta            │             22 │ code cell          │" table);
  check "table bottom"
    (List.mem "└─────────────────┴────────────────┴────────────────────┘" table);
  check "table after" (List.mem "After the table." table);
  (* center alignment, escaped pipe, ragged rows *)
  let t2 =
    join
      (md ~width:30 "| a | b |\n| :-: | --- |\n| x \\| y | z |\n| only |")
  in
  check "escaped pipe" (contains t2 "x | y");
  check "ragged row" (contains t2 "only");
  (* narrow table wraps cells instead of overflowing *)
  let t3 =
    md ~width:24
      "| Long header name | Other |\n| --- | --- |\n| some longer cell text | x |"
  in
  check "narrow table width"
    (List.for_all (fun l -> Tui.text_width l <= 24) t3);
  check "narrow table wraps" (contains (join t3) "longer");
  (* header without delimiter is a paragraph, not a table *)
  let not_table = join (md "| a | b |\nplain") in
  check "not table" (contains not_table "| a | b |");
  (* U.4c rules: full-width thematic break, - - - and *** *)
  let rules =
    md "Before the rules.\n\n- - -\n\nBetween them.\n\n***\n\nAfter the rules."
  in
  let rule = String.concat "" (List.init 57 (fun _ -> "─")) in
  check "hr full width"
    (List.length (List.filter (fun l -> l = rule) rules) = 2);
  (* setext headings; --- under a paragraph is h2, not a rule *)
  let setext = md "Title one\n===\n\nTitle two\n---\n\nbody" in
  check "setext h1" (List.mem "Title one" setext);
  check "setext h2" (List.mem "Title two" setext);
  check "setext no rule" (not (List.mem rule setext));
  (* heading inline + closing hashes *)
  let heading = join (md "## Hello **bold** ##") in
  check "heading inline" (contains heading "Hello bold");
  check "heading hashes gone" (not (contains heading "#"));
  (* inline: strikethrough, image, autolink, escape, intraword _,
     double-backtick code, nested strong/em *)
  let inline =
    join
      (md
         "~~gone~~ ![alt](https://e.x/i.png) <https://e.x> \\*star\\* \
          a_b_c ``code ` tick`` **bold *em* end**")
  in
  check "strikethrough" (contains inline "gone");
  check "image" (contains inline "alt" && not (contains inline "i.png"));
  check "autolink" (contains inline "https://e.x");
  check "escape" (contains inline "*star*");
  check "intraword underscore" (contains inline "a_b_c");
  check "double backtick" (contains inline "code ` tick");
  check "nested" (contains inline "bold em end");
  check "markers concealed" (not (contains inline "~~"));
  (* link with title; label inline *)
  let link = join (md "[**plan**](https://e.x \"Title\")") in
  check "link title" (contains link "plan (https://e.x)");
  (* task list *)
  let tasks = join (md "- [ ] todo\n- [x] done") in
  check "task unchecked" (contains tasks "- [ ] todo");
  check "task checked" (contains tasks "- [x] done");
  (* tilde fence + longer fence containing ``` *)
  let fence =
    join (md "~~~js\nlet a = 1\n~~~\n\n````\n```\ninner\n```\n````")
  in
  check "tilde fence" (contains fence "let a = 1");
  check "long fence inner" (contains fence "inner");
  check "long fence keeps ticks" (contains fence "```");
  (* nested blockquote *)
  let quote = join (md "> outer\n> > inner") in
  check "quote" (contains quote "│ outer");
  check "nested quote" (contains quote "│ │ inner");
  (* indented code after blank *)
  let indented = join (md "para\n\n    let x = 1\n\nafter") in
  check "indented code" (contains indented "let x = 1");
  (* paragraph wraps at concealed width: link markers do not
     count (U.4a prose at width 57) *)
  let prose =
    md
      "The **runner** keeps *one* step per call. See \
       [the plan](https://opencode.ai/docs) and `Session.prompt`."
  in
  check "concealed wrap"
    (prose
     = [
         "The runner keeps one step per call. See the plan (https:/";
         "/opencode.ai/docs) and Session.prompt.";
       ]);
  (* colored: h1 bold+underline, link underline, keyword italic,
     comment italic, header cell heading color *)
  let colored =
    join
      (Tui_message.markdown_lines ~color:true ~width:57
         "# Title\n\n[plan](https://e.x)\n\n```ts\n// note\nconst x = 1\n```")
  in
  check "h1 underline" (contains colored "\027[1;4;38;2;157;124;216m");
  check "link underline" (contains colored "\027[4;38;2;86;182;194m");
  check "comment italic" (contains colored "\027[3;38;2;128;128;128m");
  check "keyword italic" (contains colored "\027[3;38;2;157;124;216m");
  let colored_table =
    join
      (Tui_message.markdown_lines ~color:true ~width:40
         "| Name |\n| --- |\n| alpha |")
  in
  check "table border color" (contains colored_table "38;2;72;72;72");
  check "table header color" (contains colored_table "\027[1;38;2;157;124;216m");
  print_endline "test_par42 ok"
