(* Differential oracle for config: runs the real lib/config.ml
   (with lib/json.ml + lib/model_ref.ml) and prints one block per
   case; the SLA harness mirrors it. Generated case tables are
   shared with config_harness.sla. *)
module C = Config
module J = Json

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let env_table =
  [
    ("A", "alpha"); ("B", ""); ("C", "a\"b"); ("D", "x\\y");
    ("E", "line1\nline2"); ("F", "{env:A}"); ("G", "}"); ("H", "{");
    ("I", "123"); ("J", "true"); ("K", "null"); ("A", "second");
  ]

let getenv name = List.assoc_opt name env_table

let kind_str = function
  | C.Conflict -> "conflict"
  | C.Invalid -> "invalid"
  | C.Removed -> "removed"
  | C.Unsupported -> "unsupported"

let show_diags diags =
  List.iter
    (fun (d : C.diagnostic) ->
      Printf.printf "d %s:%s:%s\n" (kind_str d.kind)
        (String.concat "." d.path) d.message)
    diags

let show_info label (info : C.t) =
  Printf.printf "%s info=%s eurl=%s extra=[%s]\n" label
    (J.to_string (C.info_to_json info))
    (match info.enterprise_url with Some u -> u | None -> "-")
    (String.concat ";"
       (List.map (fun (k, v) -> k ^ "=" ^ J.to_string v) info.extra))

let decode_value label value =
  match C.decode value with
  | Ok (info, diags) ->
      Printf.printf "D %s ok=true diags=%d\n" label (List.length diags);
      show_info label info;
      show_diags diags
  | Error diags ->
      Printf.printf "D %s ok=false diags=%d\n" label (List.length diags);
      show_diags diags

let decode_case label text =
  match J.parse text with
  | Ok value -> decode_value label value
  | Error e -> Printf.printf "D %s parse-error %s\n" label e.J.message

let parse_case label text =
  match C.parse_text ~getenv text with
  | Ok (info, diags) ->
      Printf.printf "P %s ok=true diags=%d\n" label (List.length diags);
      show_info label info;
      show_diags diags
  | Error e ->
      Printf.printf "P %s ok=false err=%s|%d|%d|%d\n" label e.J.message
        e.J.offset e.J.line e.J.column

let subst_case label text =
  Printf.printf "S %s =%s\n" label (esc (C.substitute_env ~getenv text))

let merge_case label texts =
  let total_diags = ref 0 in
  let entries =
    List.filter_map
      (fun text ->
        match J.parse text with
        | Ok value -> (
            match C.decode value with
            | Ok (info, diags) ->
                total_diags := !total_diags + List.length diags;
                Some info
            | Error _ -> None)
        | Error _ -> None)
      texts
  in
  Printf.printf "M %s entries=%d diags=%d\n" label (List.length entries)
    !total_diags;
  show_info label (C.merge entries)

let hand_steps raw =
  decode_value ("steps:" ^ raw)
    (J.Object
       [
         ( "agents",
           J.Object [ ("a", J.Object [ ("steps", J.Number raw) ]) ] );
       ])

let () =
  Printf.printf "empty info=%s\n" (J.to_string (C.info_to_json C.empty));
  Printf.printf "extra_fields=%s\n" (String.concat "," C.extra_fields);
  Printf.printf "selection=%s\n"
    (J.to_string
       (C.selection_to_json
          (Model_ref.make ~provider_id:"p" ~model_id:"m" ~variant:"v" ())));
  Printf.printf "selection-novariant=%s\n"
    (J.to_string
       (C.selection_to_json
          (Model_ref.make ~provider_id:"p" ~model_id:"m" ())));
  List.iter
    (fun (label, effect) ->
      Printf.printf "perm %s=%s\n" label
        (J.to_string
           (C.permission_rule_to_json
              { C.action = "a"; resource = "r"; effect })))
    [ ("allow", C.Allow); ("deny", C.Deny); ("ask", C.Ask) ];

  decode_case {|empty|} {|{}|};
  decode_case {|scalars|} {|{"$schema":"https://x/schema.json","shell":"bash","default_agent":"build","update":"auto","share":"manual","username":"u1","timezone":"Asia/Shanghai","automations":true,"snapshots":false}|};
  decode_case {|scalars-bad|} {|{"$schema":1,"shell":true,"default_agent":null,"update":"sometimes","share":"x","username":[],"timezone":{},"automations":"yes","snapshots":0}|};
  decode_case {|literals|} {|{"update":"disable","share":"disabled"}|};
  decode_case {|literals2|} {|{"update":"notify","share":"auto"}|};
  decode_case {|unknown|} {|{"nope":1,"shell":"zsh","also_unknown":{"a":1}}|};
  decode_case {|model-str|} {|{"model":"anthropic/claude-sonnet-4"}|};
  decode_case {|model-variant|} {|{"model":"openai/gpt-5#high"}|};
  decode_case {|model-obj|} {|{"model":{"providerID":"openai","model":"gpt-5","variant":"low"}}|};
  decode_case {|model-obj-novariant|} {|{"model":{"providerID":"openai","model":"gpt-5"}}|};
  decode_case {|model-bad1|} {|{"model":"noslash"}|};
  decode_case {|model-bad2|} {|{"model":"/model"}|};
  decode_case {|model-bad3|} {|{"model":"prov/"}|};
  decode_case {|model-bad4|} {|{"model":"prov/mod#"}|};
  decode_case {|model-bad5|} {|{"model":"prov#x/mod"}|};
  decode_case {|model-bad6|} {|{"model":"prov/mod#a#b"}|};
  decode_case {|model-bad7|} {|{"model":{"providerID":"p/x","model":"m"}}|};
  decode_case {|model-bad8|} {|{"model":{"providerID":"p","model":"m#v"}}|};
  decode_case {|model-bad9|} {|{"model":{"providerID":"","model":"m"}}|};
  decode_case {|model-bad10|} {|{"model":{"providerID":"p","model":"m","variant":""}}|};
  decode_case {|model-bad11|} {|{"model":{"providerID":"p","model":"m","variant":3}}|};
  decode_case {|model-bad12|} {|{"model":{"providerID":"p"}}|};
  decode_case {|model-bad13|} {|{"model":42}|};
  decode_case {|model-extra-keys|} {|{"model":{"providerID":"p","model":"m","extra":1}}|};
  decode_case {|perms|} {|{"permissions":[{"action":"bash","resource":"*","effect":"allow"},{"action":"edit","resource":"src/*","effect":"ask"},{"action":"web","resource":"*","effect":"deny"}]}|};
  decode_case {|perms-mixed|} {|{"permissions":[{"action":"a","resource":"r","effect":"allow"},42,{"action":"a","resource":"r"},{"action":"a","resource":"r","effect":"maybe"},{"action":1,"resource":"r","effect":"allow"},"x"]}|};
  decode_case {|perms-empty|} {|{"permissions":[]}|};
  decode_case {|perms-bad|} {|{"permissions":{}}|};
  decode_case {|policies|} {|{"policies":[{"a":1},"x",3,null,true]}|};
  decode_case {|policies-bad|} {|{"policies":"x"}|};
  decode_case {|skills|} {|{"skills":["a","b"]}|};
  decode_case {|skills-bad-elem|} {|{"skills":["a",1]}|};
  decode_case {|skills-bad|} {|{"skills":"a"}|};
  decode_case {|instructions|} {|{"instructions":["AGENTS.md","docs/x.md"]}|};
  decode_case {|commands|} {|{"commands":{"test":{"template":"run"},"lint":5}}|};
  decode_case {|commands-bad|} {|{"commands":[]}|};
  decode_case {|plugins|} {|{"plugins":["p1",{"name":"p2"},3]}|};
  decode_case {|plugins-bad|} {|{"plugins":{}}|};
  decode_case {|identities|} {|{"identities":{"id1":{"type":"oauth"},"id2":null}}|};
  decode_case {|identities-bad|} {|{"identities":"x"}|};
  decode_case {|enterprise|} {|{"enterprise":{"url":"https://ent.example","other":1}}|};
  decode_case {|enterprise-nourl|} {|{"enterprise":{"other":1}}|};
  decode_case {|enterprise-url-bad|} {|{"enterprise":{"url":5}}|};
  decode_case {|enterprise-bad|} {|{"enterprise":"https://x"}|};
  decode_case {|extra|} {|{"watcher":{"ignore":["node_modules"]},"lsp":true,"media":{"x":1},"tool_output":{"max":10},"mcp":{"servers":{}},"compaction":{"keep":{"tokens":5}},"references":{"r":1},"websearch":{"provider":"exa"},"worktree":{"enabled":true},"warming":{"enabled":false},"experimental":{"flag":1}}|};
  decode_case {|extra-formatter|} {|{"formatter":false,"watcher":1}|};
  decode_case {|agent-full|} {|{"agents":{"build":{"model":"p/m#v","request":{"headers":{"x":"1"},"body":{"temperature":0.5}},"system":"sys","description":"desc","mode":"primary","hidden":true,"color":"#a1B2c3","steps":10,"disabled":false,"permissions":[{"action":"a","resource":"r","effect":"deny"}]}}}|};
  decode_case {|agent-min|} {|{"agents":{"a":{}}}|};
  decode_case {|agent-color-bad|} {|{"agents":{"a":{"color":"red","system":"s"}}}|};
  decode_case {|agent-color-short|} {|{"agents":{"a":{"color":"#12345"}}}|};
  decode_case {|agent-color-nonhex|} {|{"agents":{"a":{"color":"#12345g"}}}|};
  decode_case {|agent-color-type|} {|{"agents":{"a":{"color":123,"system":"s"}}}|};
  decode_case {|agent-mode-bad|} {|{"agents":{"a":{"mode":"boss"}}}|};
  decode_case {|agent-steps-zero|} {|{"agents":{"a":{"steps":0}}}|};
  decode_case {|agent-steps-neg|} {|{"agents":{"a":{"steps":-3}}}|};
  decode_case {|agent-steps-float|} {|{"agents":{"a":{"steps":2.5}}}|};
  decode_case {|agent-steps-float-int|} {|{"agents":{"a":{"steps":3.0}}}|};
  decode_case {|agent-steps-exp|} {|{"agents":{"a":{"steps":1e2}}}|};
  decode_case {|agent-bad-field|} {|{"agents":{"a":{"system":1},"b":{"system":"ok"}}}|};
  decode_case {|agent-nonobject|} {|{"agents":{"a":"x","b":{}}}|};
  decode_case {|agents-bad|} {|{"agents":[]}|};
  decode_case {|agent-unknown-field|} {|{"agents":{"a":{"unknown":1,"system":"s"}}}|};
  decode_case {|provider-full|} {|{"providers":{"openai":{"canonical":"openai","name":"OpenAI","env":["OPENAI_API_KEY"],"package":"@ai-sdk/openai","settings":{"baseURL":"https://api"},"headers":{"x-a":"1","x-b":2},"body":{"store":false},"identity":"id1","discovery":{"enabled":true},"models":{"gpt-5":{"name":"GPT-5"}},"compatibility":{"supports":true}}}}|};
  decode_case {|provider-min|} {|{"providers":{"p":{}}}|};
  decode_case {|provider-headers-bad|} {|{"providers":{"p":{"headers":[]}}}|};
  decode_case {|provider-models-bad|} {|{"providers":{"p":{"models":[]}}}|};
  decode_case {|provider-env-bad|} {|{"providers":{"p":{"env":"KEY"}}}|};
  decode_case {|provider-env-elem-bad|} {|{"providers":{"p":{"env":["A",1]}}}|};
  decode_case {|provider-bad-field|} {|{"providers":{"p":{"name":1},"q":{"name":"Q"}}}|};
  decode_case {|providers-bad|} {|{"providers":"x"}|};
  decode_case {|formatter-bool-true|} {|{"formatter":true}|};
  decode_case {|formatter-entries|} {|{"formatter":{"prettier":{"disabled":false,"command":["prettier","--write"],"environment":{"A":"1"},"extensions":[".js",".ts"]},"ruff":{}}}|};
  decode_case {|formatter-empty|} {|{"formatter":{}}|};
  decode_case {|formatter-all-invalid|} {|{"formatter":{"a":{"disabled":"x"},"b":5}}|};
  decode_case {|formatter-some-invalid|} {|{"formatter":{"a":{"disabled":"x"},"b":{"disabled":true}}}|};
  decode_case {|formatter-env-bad|} {|{"formatter":{"a":{"environment":{"A":1}}}}|};
  decode_case {|formatter-env-bad2|} {|{"formatter":{"a":{"environment":[]}}}|};
  decode_case {|formatter-bad|} {|{"formatter":"prettier"}|};
  decode_case {|dup-keys|} {|{"shell":"first","shell":"second","watcher":1,"watcher":2}|};
  decode_case {|nested-extra|} {|{"mcp":{"servers":{"s1":{"command":"x","args":["-y"],"env":{"K":"V"}}},"timeout":{"connect":5}}}|};
  decode_case {|numbers|} {|{"watcher":{"a":1e10,"b":-0.5,"c":12345678901234567890}}|};
  decode_case {|unicode|} {|{"shell":"caf\u00e9","username":"\u7528\u6237"}|};
  decode_case {|escapes|} {|{"shell":"a\nb\t\"q\"\\"}|};
  decode_case {|surrogate|} {|{"shell":"\ud83d\ude00"}|};
  decode_case {|lone-surrogate|} {|{"shell":"\ud83dx"}|};
  decode_case {|diag-order|} {|{"shell":1,"model":2,"update":"x","share":"y","username":3,"formatter":7,"skills":[1]}|};
  decode_case {|diag-order-agent|} {|{"agents":{"a":{"model":1,"system":2,"mode":"x","steps":0,"hidden":1}}}|};
  decode_case {|diag-order-provider|} {|{"providers":{"p":{"canonical":1,"env":"x","headers":2,"models":3}}}|};
  decode_case {|root-array|} {|[1,2]|};
  decode_case {|root-string|} {|"hello"|};
  decode_case {|root-number|} {|42|};
  decode_case {|root-null|} {|null|};
  decode_case {|root-bool|} {|true|};
  parse_case {|empty|} {||};
  parse_case {|spaces|} {|  
	 |};
  parse_case {|obj|} {|{"shell":"bash"}|};
  parse_case {|jsonc-comment|} {|// hello
{"shell":"bash", /* mid */ "username":"u"}|};
  parse_case {|jsonc-trailing|} {|{"shell":"bash",}|};
  parse_case {|jsonc-trailing-arr|} {|{"skills":["a","b",],}|};
  parse_case {|unterminated-obj|} {|{|};
  parse_case {|unterminated-arr|} {|{"skills":["a"|};
  parse_case {|missing-colon|} {|{"shell" "bash"}|};
  parse_case {|missing-value|} {|{"shell":}|};
  parse_case {|missing-comma|} {|{"shell":"bash" "username":"u"}|};
  parse_case {|unquoted-key|} {|{shell:"bash"}|};
  parse_case {|single-quote|} {|{'shell':'bash'}|};
  parse_case {|trailing-content|} {|{"shell":"bash"} extra|};
  parse_case {|trailing-obj|} {|{}{}|};
  parse_case {|bad-literal|} {|{"automations":tru}|};
  parse_case {|bad-literal2|} {|{"automations":truex}|};
  parse_case {|bad-null|} {|{"shell":nul}|};
  parse_case {|bad-number-leading-zero|} {|{"watcher":01}|};
  parse_case {|bad-number-dot|} {|{"watcher":1.}|};
  parse_case {|bad-number-leading-dot|} {|{"watcher":.5}|};
  parse_case {|bad-number-minus|} {|{"watcher":-}|};
  parse_case {|bad-number-exp|} {|{"watcher":1e}|};
  parse_case {|bad-number-plus|} {|{"watcher":+1}|};
  parse_case {|unterminated-string|} {|{"shell":"bash}|};
  parse_case {|bad-escape|} {|{"shell":"a\qb"}|};
  parse_case {|bad-unicode|} {|{"shell":"\u00zz"}|};
  parse_case {|short-unicode|} {|{"shell":"\u041"}|};
  parse_case {|control-in-string|} {|{"shell":"a	b"}|};
  parse_case {|unterminated-comment|} {|{"shell":"bash"} /* oops|};
  parse_case {|unterminated-comment2|} {|/* oops|};
  parse_case {|line-comment-eof|} {|{"shell":"bash"} // done|};
  parse_case {|root-array|} {|[1,2,3]|};
  parse_case {|root-string|} {|"x"|};
  parse_case {|env-basic|} {|{"shell":"{env:A}"}|};
  parse_case {|env-missing|} {|{"shell":"{env:NOPE}"}|};
  parse_case {|env-empty|} {|{"shell":"pre{env:B}post"}|};
  parse_case {|env-quote|} {|{"shell":"{env:C}"}|};
  parse_case {|env-backslash|} {|{"shell":"{env:D}"}|};
  parse_case {|env-newline|} {|{"shell":"{env:E}"}|};
  parse_case {|env-number|} {|{"watcher":{env:I}}|};
  parse_case {|env-bool|} {|{"automations":{env:J}}|};
  parse_case {|env-null|} {|{"shell":{env:K}}|};
  parse_case {|env-key|} {|{"{env:A}":"v"}|};
  parse_case {|env-multi|} {|{"shell":"{env:A}-{env:A}-{env:NOPE}"}|};
  parse_case {|multiline-err|} {|{
  "shell": "bash",
  "username": }|};
  parse_case {|crlf|} {|{
"shell":"bash"
}|};
  parse_case {|deep-extra|} {|{"watcher":[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[1]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]}|};
  parse_case "bom" "\xef\xbb\xbf{\"shell\":\"bash\"}";
  parse_case "deep-600" (String.make 600 '[');
  parse_case "deep-obj-520"
    (String.concat "" (List.init 520 (fun _ -> "{\"a\":"))
    ^ "1" ^ String.make 520 '}');
  parse_case "deep-obj-100"
    (String.concat "" (List.init 100 (fun _ -> "{\"a\":"))
    ^ "1" ^ String.make 100 '}');
  subst_case {|plain|} {|no placeholders here|};
  subst_case {|basic|} {|{env:A}|};
  subst_case {|embedded|} {|x{env:A}y|};
  subst_case {|missing|} {|{env:NOPE}|};
  subst_case {|empty-name|} {|{env:}|};
  subst_case {|unclosed|} {|{env:A|};
  subst_case {|extra-close|} {|{env:A}}|};
  subst_case {|nested|} {|{env:{env:A}}|};
  subst_case {|value-env|} {|{env:F}|};
  subst_case {|value-close|} {|{"a":"{env:G}"}|};
  subst_case {|value-open|} {|{"a":"{env:H}"}|};
  subst_case {|quote-raw|} {|{"a":"{env:C}"}|};
  subst_case {|backslash-raw|} {|{"a":"{env:D}"}|};
  subst_case {|newline-raw|} {|{"a":"{env:E}"}|};
  subst_case {|number-raw|} {|{"a":{env:I}}|};
  subst_case {|bool-raw|} {|{"a":{env:J}}|};
  subst_case {|null-raw|} {|{"a":{env:K}}|};
  subst_case {|not-json|} {|hello {env:A} world|};
  subst_case {|other-prefix|} {|{other:A}|};
  subst_case {|space-prefix|} {|{env :A}|};
  subst_case {|upper-prefix|} {|{ENV:A}|};
  subst_case {|name-dash|} {|{env:A-B}|};
  subst_case {|name-space|} {|{env:A B}|};
  subst_case {|close-first|} {|}{env:A}|};
  subst_case {|multi|} {|{env:A}{env:B}{env:C}|};
  subst_case {|dup-env|} {|{env:A}|};
  subst_case {|json-escaped-needed|} {|{"a":"{env:C}","b":1}|};
  subst_case {|raw-valid-string|} {|{"a":"{env:A}"}|};
  subst_case {|empty-text|} {||};
  subst_case {|just-brace|} {|{|};
  subst_case {|env-colon-only|} {|{env:|};
  merge_case {|none|} [];
  merge_case {|one-empty|} [{|{}|}];
  merge_case {|scalar-latest|} [{|{"shell":"bash","username":"a"}|}; {|{"shell":"zsh"}|}; {|{"username":"b"}|}];
  merge_case {|scalar-none-keeps|} [{|{"shell":"bash"}|}; {|{}|}];
  merge_case {|model-latest|} [{|{"model":"p1/m1"}|}; {|{"model":{"providerID":"p2","model":"m2","variant":"v"}}|}];
  merge_case {|concat|} [{|{"permissions":[{"action":"a","resource":"r","effect":"allow"}],"skills":["s1"],"instructions":["i1","i2"],"plugins":["p1"],"policies":[1]}|}; {|{"permissions":[{"action":"b","resource":"r","effect":"deny"}],"skills":["s2"],"instructions":["i2","i3"],"plugins":["p2"],"policies":[2]}|}];
  merge_case {|concat-empty-some|} [{|{"permissions":[],"skills":[]}|}; {|{}|}];
  merge_case {|concat-all-none|} [{|{"shell":"x"}|}; {|{"shell":"y"}|}];
  merge_case {|instructions-dedup|} [{|{"instructions":["a","b","a"]}|}; {|{"instructions":["b","c","a"]}|}];
  merge_case {|commands-overlay|} [{|{"commands":{"a":1,"b":2}}|}; {|{"commands":{"b":3,"c":4}}|}];
  merge_case {|identities-overlay|} [{|{"identities":{"a":1,"b":2}}|}; {|{"identities":{"a":9}}|}];
  merge_case {|agents-merge|} [{|{"agents":{"build":{"model":"p/m","system":"s1","mode":"primary","steps":5,"permissions":[{"action":"a","resource":"r","effect":"allow"}]}}}|}; {|{"agents":{"build":{"system":"s2","hidden":true,"permissions":[{"action":"b","resource":"r","effect":"ask"}]},"plan":{"mode":"subagent"}}}|}];
  merge_case {|agent-request|} [{|{"agents":{"a":{"request":{"headers":{"x":"1","y":"2"},"body":{"temperature":0.5,"max":10},"other":1}}}}|}; {|{"agents":{"a":{"request":{"headers":{"y":"3","z":"4"},"body":{"max":20},"extra":2}}}}|}];
  merge_case {|agent-request-replace|} [{|{"agents":{"a":{"request":{"headers":{"x":"1"}}}}}|}; {|{"agents":{"a":{"request":"raw"}}}|}];
  merge_case {|agent-request-scalar-older|} [{|{"agents":{"a":{"request":5}}}|}; {|{"agents":{"a":{"request":{"headers":{"x":"1"}}}}}|}];
  merge_case {|providers-merge|} [{|{"providers":{"p":{"canonical":"c1","name":"P1","env":["A"],"package":"pkg1","settings":{"a":1,"nested":{"x":1,"y":2}},"headers":{"X-A":"1","x-b":"2"},"body":{"b":1},"identity":"i1","discovery":{"d":1},"compatibility":{"c1":1,"c2":2}}}}|}; {|{"providers":{"p":{"name":"","env":["B"],"settings":{"nested":{"y":3,"z":4}},"headers":{"x-A":"9","X-C":"3"},"body":{"b2":2},"compatibility":{"c2":9,"c3":3}}}}|}];
  merge_case {|provider-name|} [{|{"providers":{"p":{"name":"First"}}}|}; {|{"providers":{"p":{"name":"Second"}}}|}];
  merge_case {|provider-canonical-reset|} [{|{"providers":{"p":{"canonical":"c1","name":"P1","env":["A"],"package":"pkg1","settings":{"a":1},"discovery":{"d":1},"models":{"m":{"name":"M"}}}}}|}; {|{"providers":{"p":{"canonical":"c2","settings":{"b":2}}}}|}];
  merge_case {|provider-canonical-same|} [{|{"providers":{"p":{"canonical":"c1","settings":{"a":1}}}}|}; {|{"providers":{"p":{"canonical":"c1","settings":{"b":2}}}}|}];
  merge_case {|provider-canonical-new|} [{|{"providers":{"p":{"settings":{"a":1}}}}|}; {|{"providers":{"p":{"canonical":"c2","settings":{"b":2}}}}|}];
  merge_case {|models-overlay|} [{|{"providers":{"p":{"models":{"m1":{"name":"M1","settings":{"a":1},"headers":{"X":"1"}},"m2":{"name":"M2"}}}}}|}; {|{"providers":{"p":{"models":{"m1":{"name":"","settings":{"b":2},"headers":{"x":"9"}},"m3":{"name":"M3"}}}}}|}];
  merge_case {|model-config-fields|} [{|{"providers":{"p":{"models":{"m":{"name":"M","compatibility":{"a":1,"b":2},"limit":{"context":100,"output":10},"capabilities":{"tools":true,"vision":false},"cost":{"input":1},"disabled":false}}}}}|}; {|{"providers":{"p":{"models":{"m":{"compatibility":{"b":9},"limit":{"output":20},"capabilities":{"vision":true},"cost":{"input":2},"disabled":true}}}}}|}];
  merge_case {|model-variants|} [{|{"providers":{"p":{"models":{"m":{"variants":[{"id":"low","settings":{"a":1},"headers":{"X":"1"}},{"id":"high","settings":{"b":2}}]}}}}}|}; {|{"providers":{"p":{"models":{"m":{"variants":[{"id":"low","settings":{"c":3},"headers":{"x":"9"}},{"id":"mid"}]}}}}}|}];
  merge_case {|model-reasoning-reset|} [{|{"providers":{"p":{"models":{"m":{"variants":[{"id":"low"}],"capabilities":{"tools":true}}}}}|}; {|{"providers":{"p":{"models":{"m":{"capabilities":{"reasoning":true}}}}}|}];
  merge_case {|model-variant-noid|} [{|{"providers":{"p":{"models":{"m":{"variants":[{"settings":{"a":1}}]}}}}}|}; {|{"providers":{"p":{"models":{"m":{"variants":[{"settings":{"b":2}},{"id":"x"}]}}}}}|}];
  merge_case {|formatter-bool-reset|} [{|{"formatter":{"prettier":{"disabled":false}}}|}; {|{"formatter":false}|}];
  merge_case {|formatter-bool-then-entries|} [{|{"formatter":false}|}; {|{"formatter":{"prettier":{"disabled":true}}}|}];
  merge_case {|formatter-entries-merge|} [{|{"formatter":{"prettier":{"disabled":false,"command":["a"],"environment":{"A":"1","B":"2"},"extensions":[".js"]}}}|}; {|{"formatter":{"prettier":{"command":["b"],"environment":{"B":"9","C":"3"}},"ruff":{"disabled":true}}}|}];
  merge_case {|formatter-empty-entries|} [{|{"formatter":{"prettier":{"disabled":false}}}|}; {|{"formatter":{}}|}];
  merge_case {|extra-order|} [{|{"watcher":1,"lsp":2,"media":3}|}; {|{"lsp":9,"mcp":4}|}];
  merge_case {|extra-mcp|} [{|{"mcp":{"timeout":{"connect":5,"request":10},"servers":{"a":{"command":"x"},"b":{"command":"y"}},"other":1}}|}; {|{"mcp":{"timeout":{"request":20},"servers":{"b":{"command":"z"},"c":{"command":"w"}}}}|}];
  merge_case {|extra-mcp-nonobject|} [{|{"mcp":{"timeout":5}}|}; {|{"mcp":{"timeout":{"connect":1}}}|}];
  merge_case {|extra-compaction|} [{|{"compaction":{"auto":true,"keep":{"tokens":100,"messages":5}}}|}; {|{"compaction":{"keep":{"tokens":200}}}|}];
  merge_case {|extra-replace|} [{|{"watcher":{"a":1}}|}; {|{"watcher":{"b":2}}|}];
  merge_case {|enterprise-merge|} [{|{"enterprise":{"url":"https://a"}}|}; {|{"enterprise":{"url":"https://b"}}|}];
  merge_case {|enterprise-url-only-first|} [{|{"enterprise":{"url":"https://a"}}|}; {|{"shell":"x"}|}];
  merge_case {|three-docs|} [{|{"shell":"a","skills":["s1"],"agents":{"x":{"system":"1"}}}|}; {|{"shell":"b","skills":["s2"],"agents":{"x":{"description":"d"},"y":{}}}|}; {|{"username":"u","skills":["s3"]}|}];
  merge_case {|empty-maps|} [{|{"agents":{},"providers":{},"commands":{}}|}; {|{}|}];
  merge_case {|empty-maps-then-full|} [{|{}|}; {|{"agents":{"a":{}}}|}];
  hand_steps {|3|};
  hand_steps {|3.0|};
  hand_steps {|3.5|};
  hand_steps {|0|};
  hand_steps {|-2|};
  hand_steps {|1e2|};
  hand_steps {|+3|};
  hand_steps {| 3|};
  hand_steps {|3_0|};
  hand_steps {|0x10|};
  hand_steps {|0x1.8p1|};
  hand_steps {|inf|};
  hand_steps {|-infinity|};
  hand_steps {|nan|};
  hand_steps {|9007199254740991|};
  hand_steps {|9007199254740992|};
  hand_steps {|2.5e1|};
  hand_steps {|.5|};
  hand_steps {|5.|};
  hand_steps {|1e999|};
  hand_steps {|0x0p999|};
  hand_steps {|nan(x)|};
  hand_steps {|infinity|};
  hand_steps {|1__2|};
  hand_steps {|_7|};
  hand_steps {|7_|};
  hand_steps {|0b101|};
  hand_steps {||};
  hand_steps {|1e-999|};
  hand_steps {|0x1p-2|};
  hand_steps {|  +4.0|};
  hand_steps {|4 |};
  decode_value "hand-dup"
    (J.Object
       [
         ("shell", J.String "first");
         ("shell", J.String "second");
         ("watcher", J.Number "1");
         ("watcher", J.Number "2");
         ( "agents",
           J.Object
             [
               ("x", J.Object [ ("system", J.String "s1") ]);
               ("x", J.Object [ ("system", J.String "s2") ]);
             ] );
       ]);
  decode_value "hand-dup-model"
    (J.Object
       [
         ( "model",
           J.Object
             [
               ("providerID", J.String "p1");
               ("providerID", J.String "p2");
               ("model", J.String "m");
             ] );
       ]);
  decode_value "hand-dup-enterprise"
    (J.Object
       [
         ( "enterprise",
           J.Object
             [ ("url", J.String "https://a"); ("url", J.String "https://b") ]
         );
       ]);
  decode_value "hand-steps-types"
    (J.Object
       [
         ( "agents",
           J.Object
             [
               ("a", J.Object [ ("steps", J.String "3") ]);
               ("b", J.Object [ ("steps", J.Bool true) ]);
               ("c", J.Object [ ("steps", J.Null) ]);
             ] );
       ]);
  decode_value "hand-dup-commands"
    (J.Object
       [
         ( "commands",
           J.Object [ ("a", J.Number "1"); ("a", J.Number "2") ] );
         ("policies", J.Array [ J.Object [ ("x", J.Number "1"); ("x", J.Number "2") ] ]);
       ]);
  decode_value "hand-dup-provider"
    (J.Object
       [
         ( "providers",
           J.Object
             [
               ( "p",
                 J.Object
                   [
                     ( "settings",
                       J.Object [ ("k", J.Number "1"); ("k", J.Number "2") ] );
                     ("name", J.String "first");
                     ("name", J.String "second");
                   ] );
             ] );
       ]);
  decode_value "hand-dup-perm"
    (J.Object
       [
         ( "permissions",
           J.Array
             [
               J.Object
                 [
                   ("action", J.String "a");
                   ("resource", J.String "r");
                   ("effect", J.String "allow");
                   ("effect", J.String "deny");
                 ];
             ] );
       ]);
  decode_value "hand-dup-agent"
    (J.Object
       [
         ( "agents",
           J.Object
             [
               ( "a",
                 J.Object
                   [
                     ("system", J.String "s1");
                     ("system", J.String "s2");
                     ( "request",
                       J.Object [ ("h", J.Number "1"); ("h", J.Number "2") ] );
                   ] );
             ] );
       ]);
  Printf.printf "S default-a =%s\n"
    (esc (C.substitute_env "{env:CFG_DIFF_A}"));
  Printf.printf "S default-missing =%s\n"
    (esc (C.substitute_env "{env:CFG_DIFF_MISSING_XYZ}"));
  (match C.parse_text "{\"shell\":\"{env:CFG_DIFF_A}\"}" with
   | Ok (info, _) -> show_info "default-parse" info
   | Error e -> Printf.printf "P default-parse err=%s\n" e.J.message)

