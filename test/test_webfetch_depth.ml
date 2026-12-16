(* Ported from the original packages/core/test/tool-webfetch.test.ts
   "WebFetchTool helpers" cases (HTML text/markdown conversion depth).
   Each group names the original test. Registration/transport cases in
   that file are covered by test_tool_web.ml. *)
open Ocaml_opencode_lib

let md = Tool_web.Webfetch.convert_html_to_markdown
let text = Tool_web.Webfetch.extract_text_from_html
let max_bytes = Tool_web.Webfetch.max_response_bytes

let check name html expected =
  let actual = md html in
  if actual <> expected then
    failwith
      (Printf.sprintf "%s\n  html:     %S\n  expected: %S\n  actual:   %S"
         name html expected actual)

let repeat s n =
  let buf = Buffer.create (String.length s * n) in
  for _ = 1 to n do
    Buffer.add_string buf s
  done;
  Buffer.contents buf

let () =
  (* ports HTML text and markdown conversions without active content *)
  let html =
    "<h1>Hello</h1><script>bad()</script><p>world <strong>wide</strong> \
     <product-name>today</product-name></p><style>.bad {}</style>"
  in
  assert (text html = "Helloworld wide today");
  check "ports conversions" html "# Hello\n\nworld **wide** today";
  (* renders headings, inline semantics, links, images, breaks, and
     thematic breaks *)
  check "headings/inline/links/images/breaks"
    "<h2>Read <em>this</em></h2><p><a href=\"https://example.com/a (b)\" \
     title=\"Example\">docs</a><br><img src=\"diagram.png\" alt=\"a ] \
     b\"></p><hr><p><del>old</del></p>"
    "## Read *this*\n\n\
     [docs](https://example.com/a%20\\(b\\) \"Example\")  \n\
     ![a \\] b](diagram.png)\n\n---\n\n~~old~~";
  (* preserves inline and preformatted code verbatim with safe fences *)
  check "inline/pre code fences"
    "<p>Use <code>say(`hello`)</code> now.</p><pre><code \
     class=\"language-ts\">const fence = ```\n&amp; stays decoded</code></pre>"
    "Use ``say(`hello`)`` now.\n\n~~~ts\nconst fence = ```\n& stays \
     decoded\n~~~";
  (* preserves inline code boundaries for %j (14 cases) *)
  List.iter
    (fun (content, expected) ->
      check
        ("inline code boundaries " ^ content)
        ("<p>Use <code>" ^ content ^ "</code>.</p>")
        ("Use " ^ expected ^ "."))
    [
      ("`x`", "`` `x` ``");
      ("`x", "`` `x ``");
      ("x`", "`` x` ``");
      ("`", "`` ` ``");
      ("``", "``` `` ```");
      ("``x`", "``` ``x` ```");
      ("say(`x`)", "``say(`x`)``");
      ("a``b`c", "```a``b`c```");
      ("x", "`x`");
      (" x ", "`  x  `");
      (" x", "`  x `");
      ("x ", "` x  `");
      ("   ", "`   `");
      (" ` ", "``  `  ``");
    ];
  (* fits inline code to its emitted boundaries (17 cases) *)
  List.iter
    (fun (name, content, spare, expected) ->
      let prefix = repeat "x" (max_bytes - (64 * 1024) - spare) in
      let html = "<p>" ^ prefix ^ "<code>" ^ content ^ "</code></p>" in
      assert (String.length html <= max_bytes);
      let output = md html in
      if
        String.sub output 0 (String.length prefix) <> prefix
        || String.sub output (String.length prefix)
             (String.length output - String.length prefix)
           <> expected
        || String.length output > max_bytes
      then failwith ("inline code budget: " ^ name))
    [
      ("discarded trailing backtick after ASCII", "x`", 7, "``x``");
      ("discarded trailing backtick after Unicode", "\240\159\152\128`", 10, "``\240\159\152\128``");
      ("discarded trailing backtick with spare room", "x`", 9, "``x``");
      ("retained trailing backtick", "x`", 10, "`` x` ``");
      ("new trailing backtick from an internal run", "x`y", 8, "``x``");
      ("leading backtick without padding room", "`x", 8, "");
      ("leading backtick alone fits", "`x", 9, "`` ` ``");
      ("leading backtick with payload fits", "`x", 10, "`` `x ``");
      ("all backticks truncated", "``", 11, "``` ` ```");
      ("all backticks fit", "``", 12, "``` `` ```");
      ("mixed internal runs truncated", "a``b`c", 11, "```a```");
      ("Unicode code point cannot fit", "\240\159\152\128`", 9, "");
      ("ordinary payload cannot fit", "x", 3, "");
      ("spaces cannot fit", "   ", 4, "");
      ("space-only prefix fits", "   ", 5, "` `");
      ("truncated prefix becomes space-only", " x", 6, "` `");
      ("discarded trailing space", "x ", 5, "`x`");
    ];
  (* keeps nested ordered and unordered lists structurally readable *)
  check "nested lists"
    "<ol start=\"3\"><li>alpha<ul><li>nested <strong>item</strong></li></ul></li><li><p>beta first</p><p>beta second</p></li></ol>"
    "3. alpha\n\n   - nested **item**\n\n4. beta first\n\n   beta second";
  (* renders blockquotes and tables as readable Markdown *)
  check "blockquote and table"
    "<blockquote><p>quoted <em>text</em></p><ul><li>point</li></ul></blockquote><table><thead><tr><th>Name</th><th>Value</th></tr></thead><tbody><tr><td>one</td><td><code>1</code></td></tr></tbody></table>"
    "> quoted *text*\n\n> - point\n\n| Name | Value |\n| --- | --- |\n| one | `1` |";
  (* decodes entities and normalizes prose whitespace without joining
     words *)
  check "entities and whitespace"
    "<p>alpha\n  <span>&amp; beta</span> <unknown>caf&eacute;</unknown>&nbsp;gamma \240\159\152\128</p><p>delta</p>"
    "alpha & beta caf\xc3\xa9\xc2\xa0gamma \240\159\152\128\n\ndelta";
  (* omits active and fallback content while retaining surrounding
     prose *)
  check "omits active content"
    "<p>before <script><b>bad</b></script><style>bad</style><noscript>bad</noscript><iframe>bad</iframe><object>bad</object><embed src=\"bad\"><meta content=\"bad\"><link href=\"bad\"><template>bad</template> after</p>"
    "before after";
  (* is deterministic and bounded for malformed input across parser
     chunks *)
  let html =
    "<main><p>" ^ repeat "visible &amp; text " 4096 ^ "</main></p></unknown>"
  in
  let first = md html in
  assert (md html = first);
  assert (String.sub first 0 29 = "visible & text visible & text");
  assert (String.length first <= String.length html);
  (* defaults to the production byte budget with room for closing
     syntax *)
  assert (max_bytes = 5 * 1024 * 1024);
  assert (String.length (md (repeat "x" max_bytes)) = max_bytes - (64 * 1024));
  (* preserves UTF-8 boundaries at the content limit (2 cases) *)
  List.iter
    (fun character ->
      let budget = max_bytes - (64 * 1024) in
      let fitting =
        "aa"
        ^ repeat character ((budget - 2) / String.length character)
      in
      assert (md fitting = fitting);
      assert (md (fitting ^ character) = fitting))
    [ "\xc3\xa9"; "\240\159\152\128" ];
  (* bounds deeply nested list output and fragmented code fences *)
  let lists = repeat "<ul><li>item" 2000 ^ repeat "</li></ul>" 2000 in
  let quotes =
    repeat "<blockquote><p>item" 2000 ^ repeat "</p></blockquote>" 2000
  in
  let code = "<pre>" ^ repeat "` x " 4096 ^ "</pre>" in
  assert (String.length (md lists) < String.length lists * 4);
  assert (String.length (md quotes) < String.length quotes * 4);
  ignore (md code);
  check "depth fallback prose"
    (repeat "<div>" 20000
    ^ "safe<script><b>bad</b>&amp;</script><p>tail &amp;</p>")
    "safe tail &";
  (* escapes prose that would otherwise become Markdown structure *)
  check "escapes prose structure"
    "<p># heading</p><p>1. item</p><p>---</p><p>a | b</p>"
    "\\# heading\n\n1\\. item\n\n\\---\n\na \\| b";
  (* preserves code whitespace and quotes every line of multiline
     blocks *)
  check "quoted code and table"
    "<blockquote><pre>line  \n\n\nnext</pre><table><tr><td>a|b</td><td>c</td></tr></table></blockquote>"
    "> ```\n> line  \n> \n> \n> next\n> ```\n\n> | a\\|b | c |\n> | --- | --- |";
  (* keeps nested blockquotes inside their outer quote *)
  check "nested blockquotes"
    "<blockquote><p>outer</p><blockquote><p>inner</p></blockquote><p>end</p></blockquote>"
    "> outer\n>\n> > inner\n>\n> end";
  (* keeps visible whitespace around inline emphasis *)
  check "emphasis whitespace"
    "<p>a<strong> b</strong> c a <em>b </em>c</p>" "a **b** c a *b* c";
  check "empty emphasis whitespace" "a<strong> </strong>b a<em> </em>b"
    "a b a b";
  (* captures formatting elements inside preformatted content as code
     only *)
  check "pre formatting as code" "<pre><b>x</b><i>y</i><del>z</del></pre>"
    "```\nxyz\n```";
  (* normalizes multiline table cells without changing their columns *)
  check "multiline table cells"
    "<table><tr><td>x<br>y</td><td><code>a|b</code></td><td><p>first</p><p>second</p></td></tr></table>"
    "| x y | `a\\|b` | first second |\n| --- | --- | --- |";
  (* flattens nested tables without corrupting the outer table *)
  check "nested tables"
    "<table><tr><th>Parent</th><th>Sibling</th></tr><tr><td>Before<table><tr><th>Key</th><th>Value</th></tr><tr><td>A</td><td>1</td></tr></table>After</td><td>Tail</td></tr></table>"
    "| Parent | Sibling |\n| --- | --- |\n| Before Key Value A 1 After | Tail |";
  (* preserves loose text around malformed table rows *)
  check "loose table text"
    "<table>before<tr><td>cell</td></tr>after</table>"
    "before after\n\n| cell |\n| --- |";
  check "table text only" "<table>alpha</table>" "alpha";
  (* escapes tilde fences and removes empty emphasis markers *)
  check "tilde fences and empty emphasis"
    "<p>~~~</p><p><strong></strong>content</p><p>~~~</p>"
    "\\~\\~\\~\n\ncontent\n\n\\~\\~\\~";
  (* does not confuse source NUL text with buffered code *)
  check "source NUL"
    "<p>before \0000\000 after</p><pre>code</pre>"
    "before \0000\000 after\n\n```\ncode\n```";
  (* preserves multiline inline code verbatim *)
  check "multiline inline code"
    "<p><code>first\n\n\nsecond  </code></p>" "` first\n\n\nsecond   `";
  (* prefixes inline code at the start of a blockquote line *)
  check "blockquote inline code"
    "<blockquote><code>x</code> y</blockquote>" "> `x` y";
  (* keeps links nested in inline code associated with their text *)
  check "link in inline code (dl)"
    "<dl><dt><code>socket = new <a href=\"#constructor\">WebSocket</a>(url)</code><dd>Creates one.</dl>"
    "**` socket = new  `[`WebSocket`](#constructor)`(url)`**\n: Creates one.";
  check "link in inline code" "<code><a href=\"#x\">x</a></code> after"
    "[`x`](#x) after";
  check "link in nested inline code (dl)"
    "<dl><dt><code><var>socket</var> = new <code><a \
     href=\"#constructor\">WebSocket</a></code>(<var>url</var>)</code><dd>Creates one.</dl>"
    "**` socket = new  `[`WebSocket`](#constructor)`(url)`**\n: Creates one.";
  check "nested anchors in code"
    "<code>a<a href=\"/x\">b<a href=\"/y\">c</a>d</a>e</code>"
    "`a`[`b`](/x)[`c`](/y)`de`";
  check "unclosed anchor in code" "<code>a<a href=\"/x\">b</code>c"
    "`a`[`b`](/x)c";
  check "block in anchor in code"
    "<code>a<a href=\"/x\"><div>b</div>c</a>d</code>"
    "`a`[](/x)\n\n`bcd`";
  (* indents nested list continuations and preserves ordered
     numbering *)
  check "list continuations"
    "<ol start=\"0\"><li value=\"4\"><p>first</p><p>continued</p><ul><li><p>nested</p><p>continued nested</p></li></ul></li><li>next</li></ol>"
    "4. first\n\n   continued\n\n   - nested\n\n     continued nested\n\n5. next";
  (* renders block content outside link syntax *)
  check "block inside link" "<a href=\"/docs\">before<div>block</div>after</a>"
    "[before](/docs)\n\nblock\n\n[after](/docs)";
  (* recovers nested anchors without unmatched Markdown syntax *)
  check "nested anchors" "<a href=\"/a\">x<a href=\"/b\">y</a>z</a>"
    "[x](/a)[y](/b)z";
  (* keeps emphasis whitespace through neutral wrappers *)
  check "emphasis through wrappers"
    "<p>a<strong><span> bold</span></strong>c</p>" "a **bold** c";
  (* flattens preformatted content inside table cells *)
  check "pre in table cell"
    "<table><tr><td><pre>a|b\nnext</pre></td><td><code>x|y</code></td></tr></table>"
    "| a\\|b next | `x\\|y` |\n| --- | --- |";
  (* preserves Unicode in inline constructs *)
  let payload = repeat "\240\159\152\128" 16 in
  check "unicode strong"
    ("<strong>" ^ payload ^ "</strong>")
    ("**" ^ payload ^ "**");
  check "unicode link"
    ("<a href=\"/docs\">" ^ payload ^ "</a>")
    ("[" ^ payload ^ "](/docs)");
  check "unicode image"
    ("<img src=\"image.png\" alt=\"" ^ payload ^ "\">")
    ("![" ^ payload ^ "](image.png)");
  check "unicode code"
    ("<code>" ^ payload ^ "</code>")
    ("`" ^ payload ^ "`");
  (* preserves block content and following lists *)
  let payload = repeat "x" 256 in
  check "block table payload"
    ("<table><tr><th>Name</th></tr><tr><td>" ^ payload ^ "</td></tr></table>")
    ("| Name |\n| --- |\n| " ^ payload ^ " |");
  check "following lists"
    ("<ul><li>" ^ payload ^ "</li></ul><ul><li>next</li></ul>")
    ("- " ^ payload ^ "\n\n- next");
  check "pre payload"
    ("<pre>" ^ payload ^ "</pre>")
    ("```\n" ^ payload ^ "\n```");
  (* keeps quoted code with long delimiter runs inside a safe closed
     fence *)
  let payload = repeat "`" 32 ^ repeat "~" 32 ^ repeat "x" 64 in
  check "quoted long fence"
    ("<blockquote><pre>" ^ payload ^ "</pre></blockquote>")
    ("> " ^ repeat "`" 33 ^ "\n> " ^ payload ^ "\n> " ^ repeat "`" 33);
  (* separates reconstructed tables from adjacent inline and quoted
     content *)
  check "table separation"
    "intro<table><tr><td>x</td></tr></table>outro<blockquote>quote<table><tr><td>cell</td></tr></table></blockquote><ul><li>item<table><tr><td>cell</td></tr></table></li></ul>"
    "intro\n\n| x |\n| --- |\n\noutro\n\n> quote\n\n> | cell |\n> | --- |\n\n- item\n\n| cell |\n| --- |";
  (* keeps multiline quoted code closed before following prose *)
  check "multiline quoted code"
    ("<blockquote><pre>" ^ repeat "x\n" 16 ^ "</pre></blockquote><p>tail</p>")
    ("> ```\n" ^ repeat "> x\n" 16 ^ "> ```\n\ntail");
  (* keeps active content suppressed when depth fallback begins *)
  check "depth fallback active content"
    ("<object>" ^ repeat "<div>" 10001 ^ "LEAK" ^ repeat "</div>" 10001
   ^ "</object><p>visible</p>")
    "visible";
  (* keeps visible text after depth fallback begins inside
     preformatted content *)
  check "depth fallback pre"
    ("<pre>" ^ repeat "<i>" 10001 ^ "visible" ^ repeat "</i>" 10001
   ^ "</pre><p>after</p>")
    "visible after";
  (* resumes links around every block structure *)
  check "links around blocks"
    "<a href=\"/x\">before<blockquote><p>quote</p></blockquote><ul><li>item</li></ul><pre>code</pre><table><tr><td>cell</td></tr></table>after</a>"
    "[before](/x)\n\n> quote\n\n- item\n\n```\ncode\n```\n\n| cell |\n| --- |\n\n[after](/x)";
  (* indents child lists from the actual parent marker width *)
  check "parent marker width"
    "<ol start=\"100\"><li>outer<ul><li>inner</li></ul></li></ol>"
    "100. outer\n\n     - inner";
  (* renders captions and definition lists with readable boundaries *)
  check "captions and definition lists"
    "<table><caption>Cache modes</caption><tr><th>Name</th><th>Meaning</th></tr><tr><td>A</td><td>Local</td></tr></table><dl><dt>Cache</dt><dd>A local store</dd><dt>Origin</dt><dd>The remote source</dd></dl>"
    "Cache modes\n\n| Name | Meaning |\n| --- | --- |\n| A | Local |\n\n**Cache**\n: A local store\n\n**Origin**\n: The remote source";
  (* falls back to row-oriented text for table spans *)
  check "table spans fallback"
    "<table><tr><th colspan=\"2\">Group</th></tr><tr><td>A</td><td rowspan=\"2\">Shared</td></tr><tr><td>B</td></tr></table>"
    "Group\n\nA | Shared\n\nB";
  (* suppresses head and hidden subtrees while retaining visible body
     content *)
  check "head and hidden"
    "<head><title>noise</title></head><body><p>visible</p><div hidden>hidden</div><div aria-hidden=\"true\">aria</div><div aria-hidden=\"false\">shown</div></body>"
    "visible\n\nshown";
  (* preserves pre breaks and normalizes multiline link titles *)
  check "pre breaks and link titles"
    "<pre>first<br>second</pre><p><a href=\"/x\" title=\"line one\n  line two\">link</a></p>"
    "```\nfirst\nsecond\n```\n\n[link](/x \"line one line two\")";
  (* renders closed and open details according to visibility *)
  check "details visibility"
    "<details><summary>Closed</summary><p>secret</p></details><details open><summary>Open</summary><p>visible</p></details>"
    "Closed\n\nOpen\n\nvisible";
  print_endline "test_webfetch_depth ok"
