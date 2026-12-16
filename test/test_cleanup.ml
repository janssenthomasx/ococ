open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let fields_of content =
  match Instructions.parse_markdown content with
  | Some (frontmatter, _body) -> frontmatter.Instructions.fields
  | None -> failwith "frontmatter did not parse"

let field_json content name =
  match List.assoc_opt name (fields_of content) with
  | Some value -> Instructions.yaml_to_json value
  | None -> failwith ("missing field " ^ name)

let json text =
  match Json.parse text with Ok value -> value | Error _ -> assert false

let () =
  (* YAML anchors, aliases, merge keys *)
  let doc =
    "---\nbase: &base\n  a: 1\n  b: two\nderived:\n  <<: *base\n  b: override\n  c: 3\nalias: *base\n---\nbody"
  in
  check "merge key fills and explicit wins"
    (field_json doc "derived"
    = json {|{"b":"override","c":3,"a":1}|});
  check "alias resolves" (field_json doc "alias" = json {|{"a":1,"b":"two"}|});
  check "flow anchor and alias"
    (field_json "---\nlist: &l [1, 2]\ncopy: *l\n---\nx" "copy"
    = json "[1,2]");
  check "unknown alias is unparseable"
    (Instructions.parse_markdown "---\nx: *nope\n---\nbody" = None);
  (* tags *)
  check "str tag"
    (field_json "---\nx: !!str 42\n---\nb" "x" = Json.String "42");
  check "int tag"
    (field_json "---\nx: !!int \"0x10\"\n---\nb" "x" = json "16");
  check "custom tag ignored"
    (field_json "---\nx: !custom hello\n---\nb" "x" = Json.String "hello");
  (* js-yaml plain scalars *)
  let scalars =
    "---\nyes_v: yes\non_v: On\nno_v: NO\noff_v: off\nhex: 0xFF\noct: 0o17\n\
     old_oct: 017\nbin: 0b101\nsex: 1:30\nunder: 1_000\ninf: .inf\n\
     date: 2026-12-17\nstamp: 2026-12-17 01:02:03\n---\nb"
  in
  check "yes bool" (field_json scalars "yes_v" = Json.Bool true);
  check "on bool" (field_json scalars "on_v" = Json.Bool true);
  check "no bool" (field_json scalars "no_v" = Json.Bool false);
  check "off bool" (field_json scalars "off_v" = Json.Bool false);
  check "hex" (field_json scalars "hex" = json "255");
  check "octal" (field_json scalars "oct" = json "15");
  check "legacy octal" (field_json scalars "old_oct" = json "15");
  check "binary" (field_json scalars "bin" = json "5");
  check "sexagesimal" (field_json scalars "sex" = json "90");
  check "underscore number" (field_json scalars "under" = json "1000");
  check "timestamp date"
    (field_json scalars "date" = Json.String "2026-12-17T00:00:00.000Z");
  check "timestamp datetime"
    (field_json scalars "stamp"
    = Json.String "2026-12-17T01:02:03.000Z");
  (* multiline plain and quoted, explicit key, spaced key *)
  check "multiline plain folds"
    (field_json "---\ndescription: first line\n  second line\n---\nb"
       "description"
    = Json.String "first line second line");
  check "multiline quoted folds"
    (field_json "---\ndescription: \"first\n  second\"\n---\nb" "description"
    = Json.String "first second");
  check "explicit key"
    (field_json "---\n? my key\n: value\n---\nb" "my key"
    = Json.String "value");
  check "spaced plain key"
    (field_json "---\nmy key: value\n---\nb" "my key" = Json.String "value");
  check "duplicate key unparseable"
    (Instructions.parse_markdown "---\na: 1\na: 2\n---\nb" = None);
  (* block scalar chomping and folding *)
  check "keep chomping"
    (field_json "---\nx: |+\n  line\n\n\ny: 1\n---\nb" "x"
    = Json.String "line\n\n\n");
  check "folded blank line"
    (field_json "---\nx: >\n  one\n  two\n\n  three\n---\nb" "x"
    = Json.String "one two\nthree\n");
  check "explicit indent"
    (field_json "---\nx: |2\n   indented\n---\nb" "x"
    = Json.String " indented\n");
  (* WHATWG redirect resolution *)
  let resolve = Tool_web.Webfetch.resolve_redirect in
  let base = "https://Example.COM:443/a/b/page.html?x=1#frag" in
  check "relative dot segments"
    (resolve ~current:base "../c/./d" = "https://example.com/a/c/d");
  check "empty location keeps query"
    (resolve ~current:base "" = "https://example.com/a/b/page.html?x=1");
  check "query only"
    (resolve ~current:base "?y=2"
    = "https://example.com/a/b/page.html?y=2");
  check "scheme relative default port"
    (resolve ~current:base "//Other.COM:443/x"
    = "https://other.com/x");
  check "absolute path dotdot"
    (resolve ~current:base "/a/%2e%2e/b" = "https://example.com/b");
  check "backslash relative"
    (resolve ~current:base "..\\c" = "https://example.com/a/c");
  check "trailing slash kept"
    (resolve ~current:base "sub/" = "https://example.com/a/b/sub/");
  check "space encoded"
    (resolve ~current:base "a b" = "https://example.com/a/b/a%20b");
  check "lenient absolute"
    (resolve ~current:base "https:example.com/x"
    = "https://example.com/x");
  check "non-special scheme untouched"
    (resolve ~current:base "mailto:a@b.c" = "mailto:a@b.c");
  check "validate mailto protocol"
    (Tool_web.Webfetch.validate_url "mailto:a@b.c"
    = Error "URL must use http:// or https://");
  check "validate empty userinfo ok"
    (Tool_web.Webfetch.validate_url "https://@example.com/" = Ok ());
  check "validate credentials"
    (Tool_web.Webfetch.validate_url "https://user@example.com/"
    = Error "URL must not include credentials");
  (* legacy normalization diagnostics *)
  let normalize text = Config_load.normalize_legacy (json text) in
  let diag_paths diagnostics =
    List.map (fun (d : Config.diagnostic) -> d.path) diagnostics
  in
  let _, diagnostics =
    normalize
      {|{"experimental":{"batch_tool":true,"automations":true,"machines":true}}|}
  in
  check "experimental unsupported and removed diagnosed"
    (diag_paths diagnostics
    = [ [ "experimental"; "batch_tool" ]; [ "experimental"; "automations" ] ]);
  let normalized, diagnostics =
    normalize {|{"watcher":{"ignore":["a",1]},"skills":42,"mcp":{}}|}
  in
  check "watcher ignore recovered"
    (Json.find "watcher" normalized
    = Some (json {|{"ignore":["a"]}|}));
  check "skills root invalid diagnosed"
    (List.mem [ "skills" ] (diag_paths diagnostics));
  check "empty mcp preserved"
    (Json.find "mcp" normalized = Some (json "{}"));
  let normalized, diagnostics =
    normalize {|{"mcp":{"only":{"enabled":true}}}|}
  in
  check "enabled-only mcp omitted"
    (Json.find "mcp" normalized = None
    && diag_paths diagnostics = [ [ "mcp"; "only" ] ]);
  let normalized, diagnostics =
    normalize
      {|{"provider":{"azure-cognitive-services":{"name":"old"},"azure":{"name":"new"}}}|}
  in
  check "provider destination collision keeps current"
    (Json.find "providers" normalized
    = Some (json {|{"azure":{"name":"new"}}|})
    && diagnostics = []);
  let _, diagnostics =
    normalize
      {|{"provider":{"x":{"id":"x","options":{"headers":{"a":1}}}}}|}
  in
  check "provider unsupported and overlay diagnosed"
    (diag_paths diagnostics
    = [ [ "provider"; "x"; "id" ]; [ "provider"; "x"; "options"; "headers" ] ]);
  let _, diagnostics =
    normalize {|{"agent":{"build":{"name":"b","model":"bad","variant":"v"}}}|}
  in
  check "agent name and selection diagnosed"
    (diag_paths diagnostics
    = [ [ "agent"; "build"; "name" ]; [ "agent"; "build"; "model" ];
        [ "agent"; "build"; "variant" ] ]);
  let normalized, diagnostics = Config_load.normalize_legacy (json "[1]") in
  check "non-object root rejected"
    (normalized = json "{}"
    && diag_paths diagnostics = [ [ "$" ] ]);
  print_endline "test_cleanup ok"
