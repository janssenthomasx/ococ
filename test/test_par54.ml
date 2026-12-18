open Ocaml_opencode_lib

let contains h n =
  let hl = String.length h and nl = String.length n in
  let rec go i = i + nl <= hl && (String.sub h i nl = n || go (i + 1)) in
  nl = 0 || go 0

let join = String.concat "\n"
let md ?(width = 60) t = Tui_message.markdown_lines ~color:false ~width t
let mdc t = join (Tui_message.markdown_lines ~color:true ~width:60 t)
let check name c = if not c then failwith ("check failed: " ^ name)

let () =
  (* reference links: conceal brackets+label, definition shown *)
  let r =
    join
      (md
         "See [the plan][p] and [p][] and [p].\n\n[p]: https://e.x/plan \"T\"")
  in
  check "full ref" (contains r "See the plan and p and p.");
  check "ref def shown" (contains r "[p]: https://e.x/plan");
  check "ref label concealed" (not (contains r "[the plan]"));
  (* unknown ref stays literal *)
  let u = join (md "[nope][missing]") in
  check "unknown ref" (contains u "nope" && not (contains u "[missing]"));
  (* image ref *)
  let im = join (md "![alt][i]\n\n[i]: https://e.x/i.png") in
  check "image ref" (contains im "alt[i]");
  (* footnote verbatim *)
  let f = join (md "text[^1]\n\n[^1]: note text") in
  check "footnote" (contains f "text^1" && contains f "[^1]: note text");
  (* entities: common set only *)
  let e = join (md "a &amp; b &lt;x&gt; &quot;q&quot; x&nbsp;y &copy;") in
  check "entities" (contains e "a & b <x> \"q\" xy &copy;");
  (* HTML block verbatim, markdown inside not parsed *)
  let h = join (md "<div>\n# not heading\n**not bold**\n</div>\n\nafter **bold**") in
  check "html block heading" (contains h "# not heading");
  check "html block bold" (contains h "**not bold**");
  check "after html" (contains h "after bold");
  let pre = join (md "<pre>\n**x**\n</pre>\n\n**y**") in
  check "pre block" (contains pre "**x**" && contains pre "y");
  let comment = join (md "<!-- **x** -->\n\n**y**") in
  check "comment atomic" (contains comment "<!-- **x** -->");
  (* inline html atomic, not autolink *)
  let ih = join (md "a <span title=\"**x**\">b</span> c") in
  check "inline html" (contains ih "<span title=\"**x**\">b</span>");
  let mail = join (md "<a href=\"mailto:x@y\">m</a>") in
  check "href not autolink" (contains mail "<a href=\"mailto:x@y\">m</a>");
  (* scheme autolink *)
  let urn = join (md "<urn:isbn:123>") in
  check "urn autolink" (contains urn "urn:isbn:123" && not (contains urn "<urn"));
  (* bare autolinks colored, text intact, trailing punct trimmed *)
  let b = mdc "see https://e.x/a_b_c, www.example.com/x. mail foo@bar.com end" in
  check "bare url text" (contains b "https://e.x/a_b_c");
  check "bare url color" (contains b "\027[4;38;2;250;178;131mhttps://e.x/a_b_c");
  check "www color" (contains b "www.example.com/x");
  check "email color" (contains b "foo@bar.com");
  (* hard break backslash concealed *)
  let hb = join (md "foo\\\nbar") in
  check "hard break" (contains hb "foo" && not (contains hb "foo\\"));
  (* highlight: TODO, decorator, tag, escape, shell var *)
  let code =
    mdc
      "```ts\n// TODO fix\n@decorator\nconst s = \"a\\nb\"\n<div class=\"x\">hi</div>\necho $HOME\n```"
  in
  check "todo color" (contains code "TODO");
  check "decorator" (contains code "@decorator");
  check "tag" (contains code "div");
  check "escape kept" (contains code "\\n");
  check "shell var" (contains code "$HOME");
  print_endline "test_par54 ok"
