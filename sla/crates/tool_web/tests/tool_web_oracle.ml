(* Tool_web differential oracle: mirrors tool_web_harness.sla
   case for case. Canonical output: one [case <id>] header per
   case, then result lines (esc-escaped). Host faces are
   scripted through the Http_engine stub (transport queue +
   shared log) and local authorize/search/select queues,
   mirroring the SLA TwWorld. *)

open Printf

module Wf = Tool_web.Webfetch
module Ws = Tool_web.Websearch

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if c = '\\' then Buffer.add_string b "\\\\"
      else if c = '\n' then Buffer.add_string b "\\n"
      else if c = '\r' then Buffer.add_string b "\\r"
      else if c = '\t' then Buffer.add_string b "\\t"
      else if n < 32 || n > 126 then Buffer.add_string b (sprintf "\\x%02x" n)
      else Buffer.add_char b c)
    s;
  Buffer.contents b

let case id = printf "case %s\n" id
let line s = printf "%s\n" s
let kv k v = printf "%s=%s\n" k (esc v)
let kv_i64 k v = printf "%s=%d\n" k v
let kv_bool k v = printf "%s=%s\n" k (if v then "true" else "false")
let opt_str = function None -> "-" | Some s -> "+" ^ esc s
let opt_str_opt has v = if has then "+" ^ esc v else "-"

let checksum s =
  let acc = ref 0 in
  String.iter (fun c -> acc := (!acc * 31 + Char.code c) mod 1000000007) s;
  !acc

let big key s =
  let len = String.length s in
  let head = if len > 120 then String.sub s 0 120 else s in
  let tail = if len > 120 then String.sub s (len - 120) 120 else s in
  printf "%s len=%d sum=%d\n" key len (checksum s);
  printf "head=%s\n" (esc head);
  printf "tail=%s\n" (esc tail)

let repeat s n =
  let b = Buffer.create (String.length s * n) in
  for _ = 1 to n do Buffer.add_string b s done;
  Buffer.contents b

let events html =
  List.iter
    (function
      | Tool_web.Open_tag (name, attrs, self_closing) ->
          printf "open %s attrs=[%s] self=%s\n" name
            (String.concat ","
               (List.map (fun (k, v) -> k ^ "=" ^ esc v) attrs))
            (if self_closing then "true" else "false")
      | Tool_web.Close_tag name -> printf "close %s\n" name
      | Tool_web.Html_text text -> printf "text %s\n" (esc text))
    (Tool_web.html_events html)

let md html = kv "md" (Wf.convert_html_to_markdown html)
let text html = kv "text" (Wf.extract_text_from_html html)

let perm_canonical (req : Tool_web.permission_request) =
  sprintf "perm action=%s resources=[%s] save=[%s] metadata=[%s] metadata_json=%s"
    req.action
    (String.concat "," req.resources)
    (String.concat "," req.save)
    (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) req.metadata))
    (match req.metadata_json with None -> "-" | Some j -> Json.to_string j)

let perm req = line (perm_canonical req)

let validate url =
  match Wf.validate_url url with
  | Ok () -> printf "validate %s -> ok\n" (esc url)
  | Error message -> printf "validate %s -> err %s\n" (esc url) (esc message)

let normalize url =
  printf "normalize %s -> %s\n" (esc url) (esc (Wf.normalize_url url))

let resolve current location =
  printf "resolve %s + %s -> %s\n" (esc current) (esc location)
    (esc (Wf.resolve_redirect ~current location))

(* ---------- scripted world ---------- *)

let auth_q : (unit, string) result list ref = ref []
let assert_q : (unit, string) result list ref = ref []
let search_q : (Ws.response, Ws.search_error) result list ref = ref []
let select_q : (Ws.selection, string) result list ref = ref []

let reset_world () =
  auth_q := [];
  assert_q := [];
  search_q := [];
  select_q := [];
  Http_engine.script := [];
  Http_engine.log := []

let pop q default =
  match !q with
  | [] -> default
  | x :: rest ->
      q := rest;
      x

let authorize (req : Tool_web.permission_request) =
  Http_engine.log := !(Http_engine.log) @ [ "authorize " ^ perm_canonical req ];
  pop auth_q (Ok ())

let assert_not_denied (req : Tool_web.permission_request) =
  Http_engine.log := !(Http_engine.log) @ [ "assert " ^ perm_canonical req ];
  pop assert_q (Ok ())

let world_log () =
  List.iter (fun l -> printf "log %s\n" (esc l)) !(Http_engine.log)

let wf_outcome = function
  | Ok (r : Wf.result) ->
      line "ok";
      kv "content_type" r.output.content_type;
      big "output" r.output.output;
      kv_bool "content_eq_output" (r.content = r.output.output);
      kv "metadata_content_type" r.metadata_content_type
  | Error message -> printf "err %s\n" (esc message)

let script raw : Http_engine.script_entry =
  {
    spawn_error = None;
    raw;
    stderr = "";
    status = Unix.WEXITED 0;
    timed_out = false;
  }

let http status headers body =
  sprintf "HTTP/1.1 %d X\r\n%s\r\n%s" status headers body

let wf_input url format timeout : Wf.input = { url; format; timeout }

let case_consts () =
  case "consts";
  kv "wf_name" Wf.name;
  kv "wf_id" Wf.id;
  kv_bool "wf_codemode" Wf.codemode;
  kv_i64 "wf_max_response_bytes" Wf.max_response_bytes;
  kv "wf_default_timeout" (Wf.timeout_text Wf.default_timeout_seconds);
  kv "wf_max_timeout" (Wf.timeout_text Wf.max_timeout_seconds);
  kv_i64 "wf_max_redirects" Wf.max_redirects;
  kv "wf_description" Wf.description;
  kv "wf_url_parameter" Wf.url_parameter;
  kv "wf_format_parameter" Wf.format_parameter;
  kv "wf_timeout_parameter" Wf.timeout_parameter;
  kv "wf_user_agent" Wf.user_agent;
  kv "accept_text" (Wf.accept_header Wf.Text);
  kv "accept_markdown" (Wf.accept_header Wf.Markdown);
  kv "accept_html" (Wf.accept_header Wf.Html);
  kv "format_text" (Wf.format_to_string Wf.Text);
  kv "format_markdown" (Wf.format_to_string Wf.Markdown);
  kv "format_html" (Wf.format_to_string Wf.Html);
  (match Wf.format_of_string "text" with
   | Some Wf.Text -> kv_i64 "of_text" 0
   | Some Wf.Markdown -> kv_i64 "of_text" 1
   | Some Wf.Html -> kv_i64 "of_text" 2
   | None -> line "of_text=-");
  (match Wf.format_of_string "HTML" with
   | Some _ -> kv_i64 "of_HTML" 9
   | None -> line "of_HTML=-");
  (match Wf.format_of_string "" with
   | Some _ -> kv_i64 "of_empty" 9
   | None -> line "of_empty=-");
  let input = Wf.default_input "http://example.com/x" in
  kv "default_url" input.url;
  kv_i64 "default_format"
    (match input.format with Wf.Text -> 0 | Wf.Markdown -> 1 | Wf.Html -> 2);
  kv_bool "default_has_timeout" (input.timeout <> None);
  kv "failure_message" (Wf.failure_message input);
  List.iter
    (fun (k, v) -> printf "header %s: %s\n" k (esc v))
    (Wf.headers Wf.Markdown "agent-x");
  kv "ws_name" Ws.name;
  kv "ws_id" Ws.id;
  kv "ws_no_results" Ws.no_results;
  kv "ws_query_parameter" Ws.query_parameter;
  kv "ws_description_2024" (Ws.description ~year:2024 ());
  kv "ws_description_1999" (Ws.description ~year:1999 ());
  kv "ws_hosted_payment" Ws.hosted_payment_required

let split_once_show label s sep =
  match Tool_web.split_once s sep with
  | None -> kv_bool (label ^ "_found") false
  | Some (l, r) ->
      kv_bool (label ^ "_found") true;
      kv (label ^ "_left") l;
      kv (label ^ "_right") r

let case_string_helpers () =
  case "string_helpers";
  kv_bool "starts_1" (Tool_web.starts_with "hello" "he");
  kv_bool "starts_2" (Tool_web.starts_with "he" "hello");
  kv_bool "starts_3" (Tool_web.starts_with "hello" "");
  kv_bool "ends_1" (Tool_web.ends_with "hello" "lo");
  kv_bool "ends_2" (Tool_web.ends_with "hello" "");
  kv_bool "contains_1" (Tool_web.contains_sub "hello" "ell");
  kv_bool "contains_2" (Tool_web.contains_sub "hello" "");
  kv_bool "contains_3" (Tool_web.contains_sub "" "x");
  kv_i64 "find_1"
    (match Tool_web.find_sub_from "hello hello" "hello" 1 with
     | Some i -> i
     | None -> -1);
  kv_i64 "find_2"
    (match Tool_web.find_sub_from "hello" "x" 0 with Some i -> i | None -> -1);
  kv_i64 "find_3"
    (match Tool_web.find_sub_from "hello" "l" (-5) with
     | Some i -> i
     | None -> -1);
  kv "trim_1" (Tool_web.trim "  a b \t\n");
  kv "trim_2" (Tool_web.trim "");
  split_once_show "split1" "a=b=c" "=";
  (match Tool_web.split_once "abc" "x" with
   | None -> kv_bool "split2_found" false
   | Some _ -> kv_bool "split2_found" true);
  split_once_show "split3" "aXXb" "XX";
  kv "slice_1" (Tool_web.slice_bytes "hello" 3);
  kv "slice_2" (Tool_web.slice_bytes "hello" 5);
  kv "slice_3" (Tool_web.slice_bytes "hello" 99);
  kv "slice_4" (Tool_web.slice_bytes "hello" 0);
  kv "slice_5" (Tool_web.slice_bytes "hello" (-1));
  let eacute = Tool_web.utf8_of_codepoint 233 in
  kv "slice_utf8_1" (Tool_web.slice_bytes ("a" ^ eacute) 2);
  kv "slice_utf8_2" (Tool_web.slice_bytes ("a" ^ eacute) 3);
  let emoji = Tool_web.utf8_of_codepoint 128512 in
  kv "slice_utf8_3" (Tool_web.slice_bytes ("ab" ^ emoji) 4);
  kv "slice_utf8_4" (Tool_web.slice_bytes ("ab" ^ emoji) 5);
  kv "slice_utf8_5" (Tool_web.slice_bytes emoji 1);
  kv "utf8_65" (Tool_web.utf8_of_codepoint 65);
  kv "utf8_127" (Tool_web.utf8_of_codepoint 127);
  kv "utf8_128" (Tool_web.utf8_of_codepoint 128);
  kv "utf8_2047" (Tool_web.utf8_of_codepoint 2047);
  kv "utf8_2048" (Tool_web.utf8_of_codepoint 2048);
  kv "utf8_65535" (Tool_web.utf8_of_codepoint 65535);
  kv "utf8_65536" (Tool_web.utf8_of_codepoint 65536);
  kv "utf8_1114111" (Tool_web.utf8_of_codepoint 1114111)

let case_entities () =
  case "entities";
  kv "e1" (Tool_web.decode_entities "&amp;&lt;&gt;&quot;&apos;");
  kv "e2" (Tool_web.decode_entities "&nbsp;&copy;&reg;&trade;&hellip;&mdash;&ndash;");
  kv "e3" (Tool_web.decode_entities "&eacute;&Alpha;&alpha;&Omega;&omega;&rarr;&infin;&le;&ge;&ne;");
  kv "e4" (Tool_web.decode_entities "&unknown;&amp&am p;&;");
  kv "e5" (Tool_web.decode_entities "&#72;&#105;&#x48;&#X69;");
  kv "e6" (Tool_web.decode_entities "&#0;&#xD800;&#xDFFF;&#x110000;&#1114112;");
  kv "e7" (Tool_web.decode_entities "&#;&#x;&#12a;&#x12g;&#99999999999999999999;");
  kv "e8" (Tool_web.decode_entities "a & b &amp; c &&amp; d");
  kv "e9" (Tool_web.decode_entities "&frac12;&frac34;&sup2;&OElig;&Scaron;&thetasym;&spades;&diams;");
  kv "e10" (Tool_web.decode_entities "&abcdefghijklm;&abcdefghijkl;");
  kv "e11" (Tool_web.decode_entities "&#x1F600;&#128512;");
  kv "e12" (Tool_web.decode_entities "no entities at all");
  kv "e13" (Tool_web.decode_entities "");
  kv "e14" (Tool_web.decode_entities "&AMP;&Amp;&LT;");
  kv "e15" (Tool_web.decode_entities "&#0000065;&#x000041;");
  kv "e16" (Tool_web.decode_entities "&euro;&pound;&yen;&cent;&curren;&sect;&para;&middot;&bull;")

let case_html_events_1 () =
  case "html_events_1";
  events "<p class=\"x\">hi &amp; bye</p>";
  events "<DIV ID=A id=b disabled>text</DIV>";
  events "<br><hr/><img src=\"a.png\" alt='b'>";
  events "a < b and <3 hearts";
  events "<!-- comment --><!DOCTYPE html><?pi data?><p>x</p>";
  events "<![CDATA[raw <>&]]><p>y</p>";
  events "<div><span>unclosed";
  events "</p>stray</div>text";
  events "<p title=\"a>b\">q</p>";
  events "<input value=one value=two>";
  events "<a href=/path?x=1&y=2>link</a>";
  events "<p\nclass\n=\n\"spaced\"\n>z</p>"

let case_html_events_2 () =
  case "html_events_2";
  events "<p>one<p>two<div>three</div>";
  events "<ul><li>a<li>b<li>c</ul>";
  events "<table><tr><td>1<td>2<tr><td>3</table>";
  events "<select><option>a<option>b<optgroup><option>c</select>";
  events "<dl><dt>t<dd>d<dt>t2</dl>";
  events "<head><title>T</title><body>content";
  events "<button>one<button>two";
  events "<p>a<h1>head</h1>b";
  events "<form><input><input></form>";
  events "<div><p>text</div>after"

let case_html_events_3 () =
  case "html_events_3";
  events "<script>if (a<b) { x = \"</scr\" + \"ipt>\"; }</script>after";
  events "<style>a > b { color: red; }</style>text";
  events "<textarea><b>not bold</b> &amp;</textarea>";
  events "<title>a &lt; b</title><p>x</p>";
  events "<script>unterminated";
  events "<xmp><p>raw</p></xmp>done";
  events "<plaintext>rest <p> all text";
  events "<p>text</p";
  events "<p>text</";
  events "<p>text<";
  events "<!-- unterminated comment";
  events "<![CDATA[unterminated";
  events "</>empty close</ >";
  events "<p/>self<span/>";
  events "<svg><path d=\"M0 0\"/></svg>";
  events "<SCRIPT>upper</SCRIPT>";
  events "<script>var s = \"</scriptx>\";</script>"

let case_extract_text () =
  case "extract_text";
  text "<p>Hello <b>world</b></p>";
  text "<script>var x = 1;</script><p>keep</p><style>.a{}</style>";
  text "<div><noscript>no</noscript>yes<iframe>frame</iframe></div>";
  text "<p>a &amp; b &lt; c</p>";
  text "  <p>  spaced  </p>  ";
  text "<object>obj</object><embed>after";
  text "<script><script>nested</script>still</script>out";
  text "plain text no tags";
  text ""

let case_markdown_1 () =
  case "markdown_1";
  md "<p>Hello world</p>";
  md "<h1>Title</h1><p>para</p><h2>Sub</h2><h6>deep</h6>";
  md "<p>Some <strong>bold</strong> and <em>italic</em> and <del>gone</del> text</p>";
  md "<p>line one<br>line two</p><hr><p>after</p>";
  md "<div>block</div><section>sect</section><article>art</article>";
  md "<p>  multiple   spaces\n\t and\tnewlines  </p>";
  md "<p>a * b _ c [d] &lt;e&gt; | f ~ g \\ h ` i</p>";
  md "<p># hash + plus - minus 1. one 12. twelve 1a. not</p>";
  md "<p></p><p> </p><p>x</p>";
  md "<strong></strong><em> </em>text";
  md "<p><strong>bold <em>both</em></strong> plain</p>";
  md "<p>unclosed <strong>bold";
  md "<p>a<strong> b </strong>c</p>";
  md "<p><b>b</b><i>i</i><s>s</s><strike>st</strike></p>";
  md "bare text";
  md "";
  md "<span>span</span><custom-tag>custom</custom-tag>"

let case_markdown_2 () =
  case "markdown_2";
  md "<p><a href=\"https://example.com\">link</a></p>";
  md "<p><a href=\"https://example.com\" title=\"My Title\">link</a></p>";
  md "<p><a href=\"/path with spaces\">sp</a> <a href=\"/a(b)c\">paren</a> <a href=\"/back\\slash\">bs</a></p>";
  md "<p><a>no href</a> <a href=\"\">empty</a></p>";
  md "<p>before <a href=\"/x\">mid</a> after</p>";
  md "<a href=\"/outer\">outer <a href=\"/inner\">inner</a> tail</a>";
  md "<p><a href=\"/x\"><strong>bold link</strong></a></p>";
  md "<p><a href=\"/x\">a<div>block in link</div>b</a></p>";
  md "<p><a href=\"/x\" title=\"  spaced   title  \">t</a> <a href=\"/y\" title=\"\">e</a> <a href=\"/z\" title=\" \">s</a></p>";
  md "<p><img src=\"/a.png\" alt=\"alt text\"></p>";
  md "<p><img src=\"/a.png\" alt=\"a ] b \\ c\" title=\"T\"></p>";
  md "<p><img></p>";
  md "<p>text <img src=\"/i.png\" alt=\"i\"> more</p>";
  md "<p><a href=\"/x\"><img src=\"/i.png\" alt=\"i\"></a></p>";
  md "<p><a href=\"/x\"></a>empty link</p>"

let case_markdown_3 () =
  case "markdown_3";
  md "<ul><li>one</li><li>two</li></ul>";
  md "<ol><li>one</li><li>two</li></ol>";
  md "<ol start=\"5\"><li>five</li><li>six</li></ol>";
  md "<ol><li value=\"10\">ten</li><li>eleven</li></ol>";
  md "<ol start=\"abc\"><li>x</li></ol>";
  md "<ol start=\"  -3x\"><li>x</li><li>y</li></ol>";
  md "<ul><li>a<ul><li>a1</li><li>a2</li></ul></li><li>b</li></ul>";
  md "<ul><li>a<ol><li>n1</li><li>n2</li></ol></li></ul>";
  md "<li>orphan</li>";
  md "<ul><li><p>para in item</p></li><li>two</li></ul>";
  md "<ul><li>a</li>loose<li>b</li></ul>";
  md "<dl><dt>term</dt><dd>def</dd><dt>t2</dt><dd>d2</dd></dl>";
  md "<blockquote><p>quoted</p></blockquote>";
  md "<blockquote><p>a</p><blockquote><p>b</p></blockquote><p>c</p></blockquote>";
  md "<blockquote>line<br>next</blockquote>";
  md "<p>before</p><blockquote><ul><li>item</li></ul></blockquote><p>after</p>"

let case_markdown_4 () =
  case "markdown_4";
  md "<p>Use <code>x = 1</code> here</p>";
  md "<p><code> a ` b </code></p>";
  md "<p><code>``</code> <code>   </code> <code></code></p>";
  md "<pre>code block\nline2</pre>";
  md "<pre><code class=\"language-js\">var x = 1;</code></pre>";
  md "<pre><code class=\"lang-python extra\">print(1)</code></pre>";
  md "<pre><code class=\"x language-rust y\">fn main() {}</code></pre>";
  md "<pre>has ``` backticks\nand ~~~ tildes</pre>";
  md "<pre>~~~~ four tildes</pre>";
  md "<pre>trailing spaces   \n\nblank lines\n\n</pre>";
  md "<p><code>code <a href=\"/x\">link</a> more</code></p>";
  md "<p><a href=\"/x\">link <code>code</code> tail</a></p>";
  md "<p><code><a href=\"/x\">inside</a></code></p>";
  md "<pre>a<br>b</pre>";
  md "<blockquote><pre>quoted code</pre></blockquote>";
  md "<pre><b>bold</b> &amp; entities</pre>";
  md "<code>inline at top</code>";
  md "<pre></pre><p>after empty pre</p>"

let case_markdown_5 () =
  case "markdown_5";
  md "<table><tr><th>A</th><th>B</th></tr><tr><td>1</td><td>2</td></tr></table>";
  md "<table><caption>My Cap</caption><tr><td>x</td></tr></table>";
  md "<table><tr><td colspan=\"2\">wide</td></tr><tr><td>a</td><td>b</td></tr></table>";
  md "<table><tr><td>a</td><td>b</td></tr><tr><td>only</td></tr></table>";
  md "<table>loose<tr><td>x</td></tr></table>";
  md "<table><tr><td>a | b</td><td>c\\|d</td></tr></table>";
  md "<table><tr><td><strong>bold</strong> cell</td><td><code>code</code></td></tr></table>";
  md "<table><tr><td><pre>pre cell</pre></td></tr></table>";
  md "<table></table><p>after</p>";
  md "<table><tr></tr><tr><td>x</td></tr></table>";
  md "<table><tr><td>outer<table><tr><td>inner</td></tr></table></td></tr></table>";
  md "<blockquote><table><tr><td>q</td></tr></table></blockquote>";
  md "<table><tr><td>  spaced   cell  </td></tr></table>";
  md "<table><thead><tr><th>H</th></tr></thead><tbody><tr><td>B</td></tr></tbody></table>"

let case_markdown_6 () =
  case "markdown_6";
  md "<details><summary>Sum</summary><p>body</p></details>";
  md "<details open><summary>Sum</summary><p>body</p></details>";
  md "<details><p>no summary body</p></details>";
  md "<p hidden>hidden para</p><p>shown</p>";
  md "<p aria-hidden=\"true\">aria</p><p aria-hidden=\"TRUE\">aria2</p><p aria-hidden=\"false\">shown</p>";
  md "<div hidden><p>nested hidden</p></div><p>after</p>";
  md "<head><title>T</title></head><p>body</p>";
  md "<script>var a;</script><style>.x{}</style><noscript>no</noscript><p>keep</p>";
  md "<template><p>tmpl</p></template><p>keep</p>";
  md "<meta charset=\"utf-8\"><link rel=\"stylesheet\"><p>keep</p>";
  md "<details><summary><strong>bold sum</strong></summary>text</details>";
  md "<details open><details><summary>inner</summary>inner body</details>outer</details>";
  md "<p>a</p><details><summary>s</summary></details><p>b</p>"

let case_markdown_7 () =
  case "markdown_7";
  md "<p>trailing space <br>hard break</p>";
  md "<p>a</p>\n\n\n<p>b</p>";
  md "<div><div><div>deep</div></div></div>";
  md "<p>caf&eacute; &copy; 2024 &mdash; done</p>";
  md "<p>1. first</p><p>2. second</p>";
  md "<h3>Head <em>em</em> tail</h3>";
  md "<p><a href=\"/x\">link</a> and <a href=\"/y\">two</a></p>";
  md "<ul><li><a href=\"/x\">linked item</a></li></ul>";
  md "<blockquote><h2>quoted head</h2><p>para</p></blockquote>";
  md "<p>text</p><pre>code</pre><p>more</p>";
  md "<p>a<strong>b</strong>c<em>d</em>e</p>";
  md "<p><strong> a </strong></p>";
  md "<p>x</p>between<p>y</p>";
  md "<figure><img src=\"/f.png\" alt=\"fig\"><figcaption>caption</figcaption></figure>";
  md "<p>word</p><p>word</p><p>word</p>";
  let deep =
    repeat "<ul><li>" 30 ^ "bottom" ^ repeat "</li></ul>" 30
  in
  md deep

let case_markdown_big () =
  case "markdown_big";
  big "many_md" (Wf.convert_html_to_markdown (repeat "<p>abcd efgh</p>" 2000));
  big "huge_md" (Wf.convert_html_to_markdown (repeat ("<p>" ^ repeat "a" 50000 ^ "</p>") 110));
  big "pre_md"
    (Wf.convert_html_to_markdown ("<pre>" ^ repeat "x" 5200000 ^ "</pre>"));
  big "code_md"
    (Wf.convert_html_to_markdown
       ("<p><code>" ^ repeat "y" 5200000 ^ "</code></p>"));
  big "deep_md"
    (Wf.convert_html_to_markdown
       (repeat "<div>" 10002 ^ "bottom text" ^ repeat "</div>" 10002));
  big "deep_script_md"
    (Wf.convert_html_to_markdown
       (repeat "<div>" 10002 ^ "<script>hidden</script>shown"
        ^ repeat "</div>" 10002))

let case_url_validate () =
  case "url_validate";
  List.iter validate
    [
      "http://example.com/";
      "https://example.com/path?q=1#frag";
      "HTTP://EXAMPLE.COM/";
      "http://example.com:8080/";
      "http://example.com:65535/";
      "http://example.com:65536/";
      "http://example.com:0/";
      "http://example.com:/";
      "http://example.com:0x50/";
      "http://example.com:+80/";
      "http://example.com:1_0/";
      "http://example.com:99999999999999999999/";
      "http://example.com:80a/";
      "http://user:pass@example.com/";
      "http://user@example.com/";
      "http://@example.com/";
      "http://:pass@example.com/";
      "http://[::1]:8080/";
      "http://[::1]/";
      "http://[::1]:99999/";
      "http://exa mple.com/";
      "http:///path";
      "http://";
      "http://?q=1";
      "http://#frag";
      "ftp://example.com/";
      "mailto:someone@example.com";
      "data:text/plain,hi";
      "example.com/path";
      "/absolute/path";
      "";
      "://example.com";
      "http:example.com";
      "http:/example.com";
      "a:b";
      "1http://example.com";
      "ht tp://example.com";
      "  http://example.com/  ";
      "http://exam\tple.com/";
      "http://example.com/pa th";
      "https://sub.domain.example.co.uk/a/b?c=d&e=f";
      "http://example.com:080/";
      "http://example.com:-80/";
      "http://a@b@example.com/";
      "ws://example.com/";
      "http://example.com:65535x/";
      "http://example.com:0b101/";
      "http://example.com:010/";
    ]

let case_url_parts () =
  case "url_parts";
  kv "strip_1" (Wf.strip_fragment "http://x/y#frag");
  kv "strip_2" (Wf.strip_fragment "http://x/y");
  kv "strip_3" (Wf.strip_fragment "#only");
  kv "scheme_1" (opt_str (Wf.scheme_of "HTTPS://x/"));
  kv "scheme_2" (opt_str (Wf.scheme_of "x/y"));
  kv "scheme_3" (opt_str (Wf.scheme_of "://x"));
  kv "authority_1" (opt_str (Wf.authority_of "http://host:80/p?q#f"));
  kv "authority_2" (opt_str (Wf.authority_of "http://host"));
  kv "authority_3" (opt_str (Wf.authority_of "http://host?q"));
  kv "authority_4" (opt_str (Wf.authority_of "noscheme"));
  kv "authority_5" (opt_str (Wf.authority_of "http:///p"))

let case_url_normalize () =
  case "url_normalize";
  List.iter normalize
    [
      "http://example.com/";
      "HTTP://EXAMPLE.COM/Path";
      "http://example.com:80/a";
      "https://example.com:443/a";
      "https://example.com:80/a";
      "http://example.com";
      "http://example.com?x=1";
      "http:example.com/a";
      "https:/example.com/a";
      "https:\\\\example.com\\a\\b";
      "http://example.com/a/b/../c";
      "http://example.com/a/./b";
      "http://example.com/a/b/..";
      "http://example.com/a/b/.";
      "http://example.com/%2e%2e/x";
      "http://example.com/a/%2E/b";
      "http://example.com/a b?x=y z";
      "http://example.com/café";
      "  http://example.com/a  ";
      "http://user:pass@example.com/a";
      "http://[::1]:80/a";
      "http://example.com/a#frag";
      "ftp://example.com/a";
      "example.com/a";
      "http://example.com/a//b";
      "http://example.com/a/%2e%2e/%2e%2e/b";
      "http://example.com/../a";
      "http://example.com/a/.%2e/b";
      "http://example.com/a?x=<y>";
      "http://example.com/a|b^c{d}e`f\"g";
      "http://EXAMPLE.com:080/a";
      "http://example.com/a?";
      "http://example.com/a?#";
    ]

let case_url_resolve () =
  case "url_resolve";
  let base = "http://example.com/dir/page?old=1" in
  List.iter (resolve base)
    [
      "other";
      "./other";
      "../up";
      "/absolute";
      "//other.com/x";
      "https://secure.com/x";
      "?new=2";
      "";
      "#frag";
      "sub/deep?y=3#z";
      "a/b/../../c";
      "ftp://files.com/x";
      "mailto:a@b.com";
      "\\\\evil.com\\x";
      "\\absolute";
      "HTTPS:EXAMPLE.COM/X";
      "https:/one-slash";
      "a/b:c";
      "1:2";
      "with space";
      "café";
    ];
  resolve "http://example.com" "rel";
  resolve "http://example.com/" "rel";
  resolve "http://example.com/a/b/c" "../../../x";
  resolve "https://example.com:443/a" "/b";
  resolve "http://user@example.com/a/" "b";
  resolve "http://example.com/a/b?x=1" "";
  resolve "http://example.com/a/b?x=1" "?y=2";
  resolve "not a url" "rel";
  List.iter (resolve base)
    [
      "/a/./b/../c/";
      "/a/%2e%2e/b";
      "/a/.";
      "/a/..";
      "http://example.com:80/x";
      "//example.com:443/x";
      "  /trimmed  ";
      "/tab\there";
    ]

let case_timeout_text () =
  case "timeout_text";
  kv "t_30" (Wf.timeout_text 30.0);
  kv "t_0" (Wf.timeout_text 0.0);
  kv "t_neg0" (Wf.timeout_text (Int64.float_of_bits 9223372036854775808L));
  kv "t_half" (Wf.timeout_text 0.5);
  kv "t_1_25" (Wf.timeout_text 1.25);
  kv "t_119_999" (Wf.timeout_text 119.999);
  kv "t_0_1" (Wf.timeout_text 0.1);
  kv "t_0_3" (Wf.timeout_text (0.1 +. 0.2));
  kv "t_1e_7" (Wf.timeout_text 0.0000001);
  kv "t_1e_4" (Wf.timeout_text 0.0001);
  kv "t_1e_5" (Wf.timeout_text 0.00001);
  kv "t_2_675" (Wf.timeout_text 2.675);
  kv "t_big" (Wf.timeout_text 123456789.5);
  kv "t_1e15" (Wf.timeout_text 1000000000000000.0);
  kv "t_999999999999_5" (Wf.timeout_text 999999999999.5);
  kv "t_denormal" (Wf.timeout_text (Int64.float_of_bits 1L));
  kv "t_denormal2" (Wf.timeout_text (Int64.float_of_bits 2L));
  kv "t_nan" (Wf.timeout_text (Int64.float_of_bits 9221120237041090560L));
  kv "t_inf" (Wf.timeout_text (Int64.float_of_bits 9218868437227405312L));
  kv "t_neg_inf" (Wf.timeout_text (Int64.float_of_bits (-4503599627370496L)));
  kv "t_neg_half" (Wf.timeout_text (-0.5));
  kv "t_30_0000000001" (Wf.timeout_text 30.0000000001);
  kv "t_1_000000000005" (Wf.timeout_text 1.000000000005);
  kv "t_120" (Wf.timeout_text 120.0);
  kv "t_0_30000000000000004" (Wf.timeout_text 0.30000000000000004);
  kv "t_5e_324" (Wf.timeout_text 5e-324);
  kv "t_1e21" (Wf.timeout_text 1e21);
  kv "t_123_456" (Wf.timeout_text 123.456)

let case_permission_requests () =
  case "permission_requests";
  let in1 = wf_input "http://example.com/a#frag" Wf.Markdown None in
  perm (Wf.permission_request in1);
  let in2 = wf_input "https://example.com/a" Wf.Text (Some 12.5) in
  perm (Wf.permission_request in2);
  let in3 = wf_input "http://sub.example.com:8080/x?y=1" Wf.Html (Some 30.0) in
  perm (Wf.permission_request in3);
  perm (Wf.redirect_request in2 "https://other.com/target");
  let in4 = wf_input "ftp://example.com/a" Wf.Markdown None in
  perm (Wf.permission_request in4);
  let in5 = wf_input "http://example.com/a b\"q" Wf.Markdown (Some 0.0000001) in
  perm (Wf.permission_request in5);
  perm (Ws.permission_request { Ws.query = "what is \"x\" \\ y" });
  let in6 = wf_input "http://example.com/*" Wf.Markdown None in
  perm (Wf.permission_request in6);
  let in7 = wf_input "HTTP://EXAMPLE.COM/A" Wf.Markdown None in
  perm (Wf.permission_request in7)

let case_parse_response () =
  case "parse_response";
  let r1 =
    Wf.parse_response
      "HTTP/1.1 200 OK\r\nContent-Type: text/html\r\nX-A: 1\r\n\r\nbody"
  in
  (match r1 with
   | Some r ->
       kv_bool "r1_found" true;
       kv_i64 "r1_status" r.status;
       kv "r1_ct" (opt_str (Wf.header_value "content-type" r.headers));
       kv "r1_ct_upper" (opt_str (Wf.header_value "CONTENT-TYPE" r.headers));
       kv "r1_body" r.body;
       kv_bool "r1_too_large" r.body_too_large
   | None -> kv_bool "r1_found" false);
  (match
     Wf.parse_response
       "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 404 Nope\r\n\r\nmissing"
   with
   | Some r ->
       kv_i64 "r2_status" r.status;
       kv "r2_body" r.body
   | None -> kv_i64 "r2_status" (-1));
  kv_bool "r3_found" (Wf.parse_response "garbage without headers" <> None);
  kv_bool "r4_found" (Wf.parse_response "HTTP/1.1 abc OK\r\n\r\nx" <> None);
  (match
     Wf.parse_response
       "HTTP/1.1 200\r\nBadLine\r\nX-B:  two  \r\nx-b: second\r\n\r\nb"
   with
   | Some r ->
       kv "r5_xb" (opt_str (Wf.header_value "x-b" r.headers));
       kv_i64 "r5_headers" (List.length r.headers)
   | None -> kv "r5_xb" "-");
  (match
     Wf.parse_response "HTTP/1.1 301 Moved\r\nLocation: /new\r\n\r\n"
   with
   | Some r -> kv "r6_location" (opt_str (Wf.header_value "location" r.headers))
   | None -> kv "r6_location" "-");
  kv_bool "r7_found"
    (Wf.parse_response "HTTP/1.1 200 OK\nContent-Type: text/plain\n\nbody"
     <> None);
  kv_bool "r8_found"
    (Wf.parse_response "HTTP/1.1 100 Continue\r\n\r\n" <> None);
  (match
     Wf.parse_response
       "HTTP/2 200\r\ncontent-type: text/plain; charset=utf-8\r\n\r\na\r\n\r\nb"
   with
   | Some r -> kv "r9_body" r.body
   | None -> kv "r9_body" "-");
  kv_bool "r10_found" (Wf.parse_response "" <> None);
  (match
     Wf.parse_response "HTTP/1.1 200 OK\r\nX-Empty:\r\nX-Space: \r\n\r\nx"
   with
   | Some r ->
       kv "r11_empty" (opt_str (Wf.header_value "x-empty" r.headers));
       kv "r11_space" (opt_str (Wf.header_value "x-space" r.headers))
   | None -> kv "r11_empty" "-");
  (match Wf.parse_response "HTTP/1.1 200 OK\r\nX-A: a:b:c\r\n\r\nx" with
   | Some r -> kv "r12_xa" (opt_str (Wf.header_value "x-a" r.headers))
   | None -> kv "r12_xa" "-")

let run_wf ?(curl_path = "curl") input =
  wf_outcome
    (Wf.execute ~curl_path ~authorize ~assert_not_denied input)

let case_wf_execute_1 () =
  case "wf_execute_1";
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: text/html\r\n" "<h1>Hi</h1><p>body</p>") ];
  let in1 = wf_input "http://example.com/a" Wf.Markdown None in
  run_wf in1;
  world_log ();
  reset_world ();
  Http_engine.script :=
    [
      script
        (http 200 "Content-Type: text/html; charset=utf-8\r\n"
           "<p>text <b>bold</b></p>");
    ];
  run_wf (wf_input "http://example.com/a" Wf.Text None);
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: TEXT/HTML\r\n" "<p>raw</p>") ];
  run_wf (wf_input "http://example.com/a" Wf.Html None);
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: text/plain\r\n" "<p>not html</p>") ];
  run_wf in1;
  reset_world ();
  Http_engine.script := [ script (http 200 "" "no content type") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: application/json\r\n" "{\"a\":1}") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: application/vnd.api+json\r\n" "{}") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: image/png\r\n" "PNGDATA") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: image/svg+xml\r\n" "<svg></svg>") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: application/pdf\r\n" "%PDF") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 404 "Content-Type: text/plain\r\n" "missing") ];
  run_wf in1;
  reset_world ();
  Http_engine.script := [ script (http 500 "" "boom") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: text/html\r\n" "<p>x</p>") ];
  run_wf ~curl_path:"curl-custom"
    (wf_input "HTTP://EXAMPLE.COM/A B" Wf.Markdown None);
  world_log ()

let case_wf_execute_2 () =
  case "wf_execute_2";
  let in1 = wf_input "http://example.com/start" Wf.Markdown None in
  reset_world ();
  Http_engine.script :=
    [
      script (http 302 "Location: /target\r\n" "");
      script (http 200 "Content-Type: text/plain\r\n" "landed");
    ];
  run_wf in1;
  world_log ();
  reset_world ();
  Http_engine.script :=
    [
      script (http 301 "Location: https://other.com/x\r\n" "");
      script (http 200 "Content-Type: text/plain\r\n" "cross");
    ];
  run_wf in1;
  world_log ();
  reset_world ();
  Http_engine.script :=
    [ script (http 302 "Location: ftp://files.com/x\r\n" "") ];
  run_wf in1;
  reset_world ();
  Http_engine.script := [ script (http 302 "Location: /target\r\n" "") ];
  assert_q := [ Error "redirect denied" ];
  run_wf in1;
  world_log ();
  reset_world ();
  Http_engine.script :=
    List.init 12 (fun _ -> script (http 302 "Location: /loop\r\n" ""));
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 300 "Location: /target\r\n" "multi") ];
  run_wf in1;
  reset_world ();
  Http_engine.script := [ script (http 302 "Location: \r\n" "empty loc") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      script
        (http 200 "Location: /ignored\r\nContent-Type: text/plain\r\n"
           "ok body");
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      script (http 307 "Location: ../up\r\n" "");
      script (http 308 "Location: final\r\n" "");
      script (http 200 "Content-Type: text/plain\r\n" "done");
    ];
  run_wf in1;
  world_log ();
  reset_world ();
  Http_engine.script :=
    [ script (http 303 "Location: http://user:pass@evil.com/\r\n" "") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    List.init 10 (fun _ -> script (http 302 "Location: /hop\r\n" ""))
    @ [ script (http 200 "Content-Type: text/plain\r\n" "ten hops") ];
  run_wf in1

let case_wf_execute_3 () =
  case "wf_execute_3";
  let in1 = wf_input "http://example.com/a" Wf.Markdown None in
  reset_world ();
  Http_engine.script :=
    [
      script (http 403 "cf-mitigated: challenge\r\n" "cf");
      script (http 200 "Content-Type: text/plain\r\n" "passed");
    ];
  run_wf in1;
  world_log ();
  reset_world ();
  Http_engine.script :=
    [
      script (http 403 "cf-mitigated: challenge\r\n" "cf");
      script (http 403 "cf-mitigated: challenge\r\n" "cf2");
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [ script (http 403 "Content-Type: text/plain\r\n" "forbidden") ];
  run_wf in1;
  reset_world ();
  Http_engine.script := [ script (http 403 "cf-mitigated: other\r\n" "x") ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      {
        spawn_error = Some "spawn failed: no curl";
        raw = "";
        stderr = "";
        status = Unix.WEXITED 0;
        timed_out = false;
      };
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      {
        spawn_error = None;
        raw = "garbage";
        stderr = "  curl: (6) Could not resolve host  \n";
        status = Unix.WEXITED 6;
        timed_out = false;
      };
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      {
        spawn_error = None;
        raw = "garbage";
        stderr = "";
        status = Unix.WEXITED 7;
        timed_out = false;
      };
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      {
        spawn_error = None;
        raw = "garbage";
        stderr = "";
        status = Unix.WSIGNALED 9;
        timed_out = false;
      };
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      {
        spawn_error = None;
        raw = "";
        stderr = "";
        status = Unix.WEXITED 0;
        timed_out = true;
      };
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      script
        (http 200 "Content-Type: text/plain\r\n" (repeat "x" 6291500));
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      script
        (http 200 "Content-Type: text/plain\r\n" (repeat "x" 5242879));
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      script
        (http 200 "Content-Type: text/plain\r\n" (repeat "x" 5242880));
    ];
  run_wf in1;
  reset_world ();
  Http_engine.script :=
    [
      script
        (http 200 "Content-Type: text/plain\r\n" (repeat "x" 5242881));
    ];
  run_wf in1

let case_wf_execute_4 () =
  case "wf_execute_4";
  reset_world ();
  run_wf (wf_input "http://example.com/a" Wf.Markdown (Some 0.0));
  run_wf (wf_input "http://example.com/a" Wf.Markdown (Some (-5.0)));
  run_wf (wf_input "http://example.com/a" Wf.Markdown (Some 120.5));
  run_wf
    (wf_input "http://example.com/a" Wf.Markdown
       (Some (Int64.float_of_bits 9221120237041090560L)));
  run_wf
    (wf_input "http://example.com/a" Wf.Markdown
       (Some (Int64.float_of_bits 9218868437227405312L)));
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: text/plain\r\n" "ok") ];
  run_wf (wf_input "http://example.com/a" Wf.Markdown (Some 120.0));
  world_log ();
  reset_world ();
  run_wf (wf_input "example.com/no-scheme" Wf.Markdown None);
  run_wf (wf_input "ftp://example.com/a" Wf.Markdown None);
  run_wf (wf_input "http://user:pass@example.com/a" Wf.Markdown None);
  reset_world ();
  auth_q := [ Error "Permission denied: webfetch" ];
  run_wf (wf_input "http://example.com/a#frag" Wf.Markdown (Some 5.0));
  world_log ();
  reset_world ();
  Http_engine.script :=
    [ script (http 200 "Content-Type: text/plain\r\n" "tiny timeout ok") ];
  run_wf (wf_input "http://example.com/a" Wf.Markdown (Some 0.001));
  reset_world ();
  run_wf
    (wf_input "http://example.com/a" Wf.Markdown
       (Some (Int64.float_of_bits (-4503599627370496L))));
  reset_world ();
  Http_engine.script := [ script (http 100 "" "") ];
  run_wf (wf_input "http://example.com/a" Wf.Markdown (Some 120.0))

let case_convert () =
  case "convert";
  kv "c1" (Wf.convert "<p>x</p>" "text/html" Wf.Markdown);
  kv "c2" (Wf.convert "<p>x</p>" "text/html" Wf.Text);
  kv "c3" (Wf.convert "<p>x</p>" "text/html" Wf.Html);
  kv "c4" (Wf.convert "<p>x</p>" "text/plain" Wf.Markdown);
  kv "c5" (Wf.convert "<p>x</p>" "application/xhtml+xml" Wf.Markdown);
  kv "c6" (Wf.convert "<p>x</p>" "text/html; charset=utf-8" Wf.Markdown);
  kv "c7" (Wf.convert "<p>x</p>" "TEXT/HTML" Wf.Markdown);
  kv "c8" (Wf.convert "<p>x</p>" "" Wf.Markdown);
  kv "mime_essence_1" (Wf.mime_essence "Text/HTML; Charset=UTF-8");
  kv "mime_essence_2" (Wf.mime_essence "");
  kv "mime_essence_3" (Wf.mime_essence "  application/json  ");
  kv_bool "img_png" (Wf.is_image_attachment "image/png");
  kv_bool "img_svg" (Wf.is_image_attachment "image/svg+xml");
  kv_bool "img_fastbid" (Wf.is_image_attachment "image/vnd.fastbidsheet");
  kv_bool "img_text" (Wf.is_image_attachment "text/plain");
  kv_bool "textual_empty" (Wf.is_textual "");
  kv_bool "textual_text" (Wf.is_textual "text/css");
  kv_bool "textual_json" (Wf.is_textual "application/json");
  kv_bool "textual_plusjson" (Wf.is_textual "application/ld+json");
  kv_bool "textual_xml" (Wf.is_textual "application/xml");
  kv_bool "textual_plusxml" (Wf.is_textual "image/svg+xml");
  kv_bool "textual_js" (Wf.is_textual "application/javascript");
  kv_bool "textual_pdf" (Wf.is_textual "application/pdf");
  kv_bool "textual_png" (Wf.is_textual "image/png")

let ws_result url title content published : Ws.search_result =
  { url; title; content; published }

let case_ws_messages () =
  case "ws_messages";
  let input : Ws.input = { query = "rust async" } in
  kv "fallback" (Ws.fallback_message input);
  kv "m_mcp"
    (Ws.request_error_message input
       (Ws.Request
          {
            provider_id = "exa";
            status = Some 500;
            mcp_message = Some "provider exploded";
          }));
  kv "m_none"
    (Ws.request_error_message input
       (Ws.Request { provider_id = "exa"; status = None; mcp_message = None }));
  kv "m_402_oc"
    (Ws.request_error_message input
       (Ws.Request
          { provider_id = "opencode"; status = Some 402; mcp_message = None }));
  kv "m_402_other"
    (Ws.request_error_message input
       (Ws.Request { provider_id = "exa"; status = Some 402; mcp_message = None }));
  kv "m_429"
    (Ws.request_error_message input
       (Ws.Request { provider_id = "exa"; status = Some 429; mcp_message = None }));
  kv "m_401"
    (Ws.request_error_message input
       (Ws.Request { provider_id = "exa"; status = Some 401; mcp_message = None }));
  kv "m_500"
    (Ws.request_error_message input
       (Ws.Request { provider_id = "exa"; status = Some 500; mcp_message = None }));
  kv "m_404"
    (Ws.request_error_message input
       (Ws.Request { provider_id = "exa"; status = Some 404; mcp_message = None }));
  kv "m_required" (Ws.request_error_message input Ws.Provider_required);
  kv "m_notfound" (Ws.request_error_message input (Ws.Provider_not_found "nope"));
  kv "m_disabled" (Ws.request_error_message input Ws.Disabled);
  kv "m_mcp_empty"
    (Ws.request_error_message input
       (Ws.Request
          { provider_id = "exa"; status = None; mcp_message = Some "" }))

let case_ws_iso () =
  case "ws_iso";
  kv "iso_0" (Ws.iso_of_epoch_ms 0.0);
  kv "iso_1" (Ws.iso_of_epoch_ms 1.0);
  kv "iso_999" (Ws.iso_of_epoch_ms 999.0);
  kv "iso_1000" (Ws.iso_of_epoch_ms 1000.0);
  kv "iso_1700000000123" (Ws.iso_of_epoch_ms 1700000000123.0);
  kv "iso_neg1" (Ws.iso_of_epoch_ms (-1.0));
  kv "iso_neg_day" (Ws.iso_of_epoch_ms (-86400000.0));
  kv "iso_9999" (Ws.iso_of_epoch_ms 253402300799999.0);
  kv "iso_10000" (Ws.iso_of_epoch_ms 253402300800000.0);
  kv "iso_year0" (Ws.iso_of_epoch_ms (-62167219200000.0));
  kv "iso_year_neg1" (Ws.iso_of_epoch_ms (-62198755200000.0));
  kv "iso_frac" (Ws.iso_of_epoch_ms 1500.7);
  kv "iso_neg_frac" (Ws.iso_of_epoch_ms (-1500.7));
  kv "iso_leap" (Ws.iso_of_epoch_ms 951782400000.0);
  kv "iso_1900" (Ws.iso_of_epoch_ms (-2208988800000.0));
  kv "iso_half_day" (Ws.iso_of_epoch_ms 43200000.0);
  kv "iso_86399999" (Ws.iso_of_epoch_ms 86399999.0)

let case_ws_content () =
  case "ws_content";
  kv "empty" (Ws.to_model_content []);
  kv "full"
    (Ws.to_model_content
       [
         ws_result "https://a.com" (Some "Title A") (Some "body a")
           (Some 1700000000123.0);
       ]);
  kv "bare" (Ws.to_model_content [ ws_result "https://b.com" None None None ]);
  kv "zero_pub_empty"
    (Ws.to_model_content
       [ ws_result "https://c.com" (Some "") (Some "") (Some 0.0) ]);
  kv "two"
    (Ws.to_model_content
       [
         ws_result "https://d.com" (Some "D") None (Some (-1.0));
         ws_result "https://e.com" None (Some "only content") None;
       ]);
  kv "special"
    (Ws.to_model_content
       [
         ws_result "https://f.com" (Some "T [x] (y)")
           (Some "multi\nline\ncontent") (Some 951782400000.0);
       ])

let search ?provider_id ~query () =
  Http_engine.log :=
    !(Http_engine.log)
    @ [
        sprintf "search provider=%s query=%s"
          (match provider_id with None -> "-" | Some p -> p)
          query;
      ];
  pop search_q (Error Ws.Disabled)

let select_provider () =
  Http_engine.log := !(Http_engine.log) @ [ "select" ];
  pop select_q (Error "no select step")

let persist_selection (selection : Ws.selection) =
  let text =
    match selection with
    | Ws.Random -> "persist random"
    | Ws.Provider p -> "persist provider=" ^ p
    | Ws.Disable -> "persist disable"
    | Ws.Cancelled -> "persist cancelled"
    | Ws.Already_selected -> "persist already_selected"
  in
  Http_engine.log := !(Http_engine.log) @ [ text ]

let ws_outcome = function
  | Ok (r : Ws.result) ->
      line "ok";
      kv "metadata_provider" r.metadata_provider;
      kv_i64 "results" (List.length r.output);
      List.iter
        (fun (res : Ws.search_result) ->
          printf "result url=%s title=%s\n" (esc res.url)
            (match res.title with None -> "-" | Some t -> "+" ^ esc t))
        r.output;
      kv "content" r.content
  | Error (f : Ws.failure) ->
      printf "err message=%s type=%s provider=%s\n" (esc f.message)
        (esc f.type_)
        (match f.provider with None -> "-" | Some p -> "+" ^ esc p)

let run_ws ?select ?persist input =
  ws_outcome
    (Ws.execute_full ~authorize ~search ?select_provider:select
       ?persist_selection:persist input)

let case_ws_execute_1 () =
  case "ws_execute_1";
  let input : Ws.input = { query = "latest rust" } in
  reset_world ();
  auth_q := [ Error "Permission denied: websearch" ];
  run_ws input;
  world_log ();
  reset_world ();
  search_q :=
    [
      Ok
        {
          Ws.provider_id = "exa";
          results =
            [
              ws_result "https://a.com" (Some "A") (Some "body")
                (Some 1700000000000.0);
            ];
        };
    ];
  run_ws input;
  world_log ();
  reset_world ();
  search_q :=
    [
      Error
        (Ws.Request
           { provider_id = "exa"; status = Some 429; mcp_message = None });
    ];
  run_ws input;
  reset_world ();
  search_q := [ Error Ws.Disabled ];
  run_ws input;
  reset_world ();
  search_q := [ Error (Ws.Provider_not_found "nope") ];
  run_ws input;
  reset_world ();
  search_q := [ Error Ws.Provider_required ];
  run_ws input;
  world_log ();
  reset_world ();
  search_q := [ Ok { Ws.provider_id = "opencode"; results = [] } ];
  run_ws input;
  reset_world ();
  search_q :=
    [
      Error
        (Ws.Request
           {
             provider_id = "opencode";
             status = Some 402;
             mcp_message = None;
           });
    ];
  (match Ws.execute ~authorize ~search input with
   | Ok _ ->
       kv_bool "simple_ok" true;
       kv "simple_error" ""
   | Error message ->
       kv_bool "simple_ok" false;
       kv "simple_error" message);
  reset_world ();
  search_q :=
    [
      Ok
        {
          Ws.provider_id = "tavily";
          results = [ ws_result "https://z.com" None None None ];
        };
    ];
  (match Ws.execute ~authorize ~search input with
   | Ok r ->
       kv_bool "simple9_ok" true;
       kv "simple9_content" r.content;
       kv "simple9_provider" r.metadata_provider
   | Error _ -> kv_bool "simple9_ok" false)

let case_ws_execute_2 () =
  case "ws_execute_2";
  let input : Ws.input = { query = "q" } in
  reset_world ();
  search_q := [ Error Ws.Provider_required ];
  select_q := [ Error "form failed" ];
  run_ws ~select:select_provider input;
  world_log ();
  reset_world ();
  search_q := [ Error Ws.Provider_required ];
  select_q := [ Ok Ws.Cancelled ];
  run_ws ~select:select_provider input;
  reset_world ();
  search_q :=
    [
      Error Ws.Provider_required;
      Ok
        {
          Ws.provider_id = "stored";
          results = [ ws_result "https://a.com" (Some "A") None None ];
        };
    ];
  select_q := [ Ok Ws.Already_selected ];
  run_ws ~select:select_provider input;
  world_log ();
  reset_world ();
  search_q := [ Error Ws.Provider_required ];
  select_q := [ Ok Ws.Disable ];
  run_ws ~select:select_provider ~persist:persist_selection input;
  world_log ();
  reset_world ();
  search_q := [ Error Ws.Provider_required ];
  select_q := [ Ok Ws.Disable ];
  run_ws ~select:select_provider input;
  world_log ();
  reset_world ();
  search_q :=
    [
      Error Ws.Provider_required;
      Ok { Ws.provider_id = "random-one"; results = [] };
    ];
  select_q := [ Ok Ws.Random ];
  run_ws ~select:select_provider ~persist:persist_selection input;
  world_log ();
  reset_world ();
  search_q :=
    [
      Error Ws.Provider_required;
      Error
        (Ws.Request
           { provider_id = "exa"; status = Some 401; mcp_message = None });
    ];
  select_q := [ Ok (Ws.Provider "exa") ];
  run_ws ~select:select_provider ~persist:persist_selection input;
  world_log ();
  reset_world ();
  search_q := [ Error Ws.Provider_required; Error Ws.Provider_required ];
  select_q := [ Ok (Ws.Provider "exa") ];
  run_ws ~select:select_provider input;
  world_log ();
  reset_world ();
  search_q :=
    [ Error Ws.Provider_required; Error (Ws.Provider_not_found "gone") ];
  select_q := [ Ok Ws.Already_selected ];
  run_ws ~select:select_provider input

let () =
  case_consts ();
  case_string_helpers ();
  case_entities ();
  case_html_events_1 ();
  case_html_events_2 ();
  case_html_events_3 ();
  case_extract_text ();
  case_markdown_1 ();
  case_markdown_2 ();
  case_markdown_3 ();
  case_markdown_4 ();
  case_markdown_5 ();
  case_markdown_6 ();
  case_markdown_7 ();
  case_markdown_big ();
  case_url_validate ();
  case_url_parts ();
  case_url_normalize ();
  case_url_resolve ();
  case_timeout_text ();
  case_permission_requests ();
  case_parse_response ();
  case_wf_execute_1 ();
  case_wf_execute_2 ();
  case_wf_execute_3 ();
  case_wf_execute_4 ();
  case_convert ();
  case_ws_messages ();
  case_ws_iso ();
  case_ws_content ();
  case_ws_execute_1 ();
  case_ws_execute_2 ()
