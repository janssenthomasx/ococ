(* Differential oracle for the mcp_resilience crate: prints
   canonical lines from the OCaml original
   (lib/mcp_resilience.ml) with stub Mcp/Provider_bedrock/Kv/
   Sqlite_store modules carrying the real dependency surfaces
   (types + decode_skill + string_field from lib/mcp.ml,
   sha256 from lib/provider_bedrock.ml, prefix_end from
   lib/kv.ml) and the real lib/json.ml. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let opt_esc = function Some s -> esc s | None -> "-"

let line s = print_string (s ^ "\n")

let jstr s = Json.String s
let jnum s = Json.Number s
let jobj fs = Json.Object fs
let jarr xs = Json.Array xs

let parse s =
  match Json.parse s with
  | Ok v -> v
  | Error _ -> Json.Null

let retry_canon (r : Mcp_resilience.retry) =
  Printf.sprintf "%d %d" r.failures r.retry_at

let tool_canon (t : Mcp.tool) =
  let opt_json = function
    | Some v -> esc (Mcp_resilience.canonical_json v)
    | None -> "-"
  in
  Printf.sprintf "%s|%s|%s|%s|%s|%s|%s|%s" (esc t.name) (opt_esc t.title)
    (opt_esc t.description)
    (esc (Mcp_resilience.canonical_json t.input_schema))
    (opt_json t.output_schema) (opt_json t.annotations) (opt_json t.meta)
    (if t.codemode then "1" else "0")

let skill_canon (s : Mcp.skill) =
  let res =
    match s.resources with
    | `Dynamic -> "dyn"
    | `Files files ->
        "files:"
        ^ String.concat ","
            (List.map
               (fun (f : Mcp.skill_file_entry) ->
                 Printf.sprintf "%s/%s/%d" (esc f.uri) (esc f.digest) f.size)
               files)
  in
  Printf.sprintf "%s|%s|%s" (esc s.uri) res
    (esc (Mcp_resilience.canonical_json s.raw))

let retained_canon = function
  | None -> "NONE"
  | Some (r : Mcp_resilience.retained) ->
      let tools =
        String.concat ";" (List.map tool_canon r.tools)
      in
      let skills = String.concat ";" (List.map skill_canon r.skills) in
      Printf.sprintf "tools=[%s] instr=%s skills=[%s]" tools
        (opt_esc r.instructions) skills

let () =
  (* retry chains *)
  let prev = ref None in
  for i = 0 to 7 do
    let r = Mcp_resilience.next_retry !prev (1000000 + (i * 777)) in
    line (Printf.sprintf "retry %d %s" i (retry_canon r));
    prev := Some r
  done;
  List.iter
    (fun f ->
      let r =
        Mcp_resilience.next_retry
          (Some { Mcp_resilience.failures = f; retry_at = 0 })
          5000
      in
      line (Printf.sprintf "retryf %d %s" f (retry_canon r)))
    [ 3; 4; 5; 52; 53; 54; 60; 61; 62; 63; 64; 69; 70; 100; 200; -1; -5 ];
  (* cold start chain *)
  let prev = ref None in
  for i = 0 to 7 do
    match Mcp_resilience.next_cold_start_retry !prev (5000 + (i * 31)) with
    | Some r ->
        line (Printf.sprintf "cold %d %s" i (retry_canon r));
        prev := Some r
    | None -> line (Printf.sprintf "cold %d NONE" i)
  done;
  (* canonical_json *)
  let canon_cases =
    [
      jobj [ ("b", jnum "1"); ("a", jnum "2") ];
      jobj
        [
          ("z", jarr [ jobj [ ("y", jnum "1"); ("x", jnum "2") ]; jstr "s" ]);
          ("a", Json.Bool true);
        ];
      jobj [ ("k", jnum "1"); ("k", jnum "2"); ("a", jnum "3") ];
      jobj [ ("a\"b", jstr "c\\d\ne\x01f"); ("", jstr "") ];
      jarr [ jnum "1e3"; jnum "-0.5"; jnum "0.10"; Json.Null; Json.Bool false ];
      jobj [];
      jarr [];
      jobj [ ("b", jobj [ ("d", jnum "4"); ("c", jnum "3") ]); ("a", jarr []) ];
      jstr "\xc3\xa9\xe2\x82\xac";
      jnum "9007199254740993";
    ]
  in
  List.iteri
    (fun i v ->
      line
        (Printf.sprintf "canon %d %s" i
           (esc (Mcp_resilience.canonical_json v))))
    canon_cases;
  (* saved_key *)
  let remote ?headers ?codemode url : Mcp.server_config =
    Mcp.Remote
      {
        Mcp.url;
        headers;
        oauth = Mcp.Oauth_default;
        identity = None;
        disabled = None;
        codemode;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  let local ?cwd ?environment command : Mcp.server_config =
    Mcp.Local
      {
        Mcp.command;
        cwd;
        environment;
        disabled = None;
        codemode = None;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  let key_cases =
    [
      Mcp_resilience.saved_key (remote "https://example.com/mcp");
      Mcp_resilience.saved_key ~workspace_id:"ws1" ~credential:"cred"
        (remote ~headers:[ ("B", "2"); ("A", "1") ] ~codemode:false
           "https://example.com/mcp");
      Mcp_resilience.saved_key (remote ~headers:[] ~codemode:true "http://x");
      Mcp_resilience.saved_key
        (remote ~headers:[ ("A", "1"); ("A", "2") ] "http://x");
      Mcp_resilience.saved_key (local [ "npx"; "-y"; "srv" ]);
      Mcp_resilience.saved_key ~workspace_id:"w" ~cwd:"/tmp/dir"
        (local ~environment:[ ("Z", "1"); ("A", "2") ] []);
      Mcp_resilience.saved_key (local ~environment:[] [ "cmd" ]);
      Mcp_resilience.saved_key ~cwd:"" (local ~cwd:"/ignored" [ "c" ]);
    ]
  in
  List.iteri
    (fun i k -> line (Printf.sprintf "key %d %s" i (esc k)))
    key_cases;
  (* encode_saved *)
  let schema = parse "{\"type\":\"object\",\"properties\":{\"q\":{\"type\":\"string\"}}}" in
  let tool1 : Mcp.tool =
    {
      Mcp.server = "srv";
      name = "search";
      title = Some "Search";
      description = Some "find things";
      input_schema = schema;
      output_schema = Some (parse "{\"type\":\"object\"}");
      annotations = Some (parse "{\"readOnly\":true}");
      meta = Some (parse "{\"v\":1}");
      codemode = true;
    }
  in
  let tool2 : Mcp.tool =
    {
      Mcp.server = "srv";
      name = "bare";
      title = None;
      description = None;
      input_schema = parse "{\"type\":\"object\"}";
      output_schema = None;
      annotations = None;
      meta = None;
      codemode = false;
    }
  in
  let skill_dyn_raw =
    parse
      "{\"uri\":\"skill://a\",\"frontmatter\":{\"name\":\"a\",\"description\":\"d\"},\"resources\":\"dynamic\"}"
  in
  let skill_files_raw =
    parse
      "{\"uri\":\"skill://b\",\"frontmatter\":{\"name\":\"b\",\"description\":\"d2\"},\"resources\":[{\"uri\":\"skill://b/SKILL.md\",\"digest\":\"abc\",\"size\":42},{\"uri\":\"skill://b/x\",\"digest\":\"def\",\"size\":0}]}"
  in
  let skill_of raw =
    match Mcp.decode_skill raw with Some s -> s | None -> failwith "skill"
  in
  let retained1 : Mcp_resilience.retained =
    {
      tools = [ tool1; tool2 ];
      instructions = Some "be nice";
      skills = [ skill_of skill_dyn_raw; skill_of skill_files_raw ];
    }
  in
  let retained0 : Mcp_resilience.retained =
    { tools = []; instructions = None; skills = [] }
  in
  line
    ("encode1 "
    ^ esc (Json.to_string (Mcp_resilience.encode_saved ~updated:1700000000000 retained1)));
  line
    ("encode0 "
    ^ esc (Json.to_string (Mcp_resilience.encode_saved ~updated:0 retained0)));
  (* decode round trip *)
  line
    ("decode_rt "
    ^ retained_canon
        (Mcp_resilience.decode_saved ~server:"srv"
           (Some (Mcp_resilience.encode_saved ~updated:1700000000000 retained1))));
  line
    ("decode_rt0 "
    ^ retained_canon
        (Mcp_resilience.decode_saved ~server:"srv"
           (Some (Mcp_resilience.encode_saved ~updated:0 retained0))));
  (* decode invalid cases *)
  let good_tool =
    "{\"name\":\"t\",\"inputSchema\":{\"type\":\"object\"}}"
  in
  let decode_cases =
    [
      ("none", None);
      ("arr", Some (jarr []));
      ("noupd", Some (parse ("{\"tools\":[" ^ good_tool ^ "]}")));
      ("updstr", Some (parse ("{\"updated\":\"5\",\"tools\":[" ^ good_tool ^ "]}")));
      ("notools", Some (parse "{\"updated\":5}"));
      ("toolsobj", Some (parse "{\"updated\":5,\"tools\":{}}"));
      ("toolnoname", Some (parse "{\"updated\":5,\"tools\":[{\"inputSchema\":{\"type\":\"object\"}}]}"));
      ("toolnoschema", Some (parse "{\"updated\":5,\"tools\":[{\"name\":\"t\"}]}"));
      ("schemarr", Some (parse "{\"updated\":5,\"tools\":[{\"name\":\"t\",\"inputSchema\":[]}]}"));
      ("schematype", Some (parse "{\"updated\":5,\"tools\":[{\"name\":\"t\",\"inputSchema\":{\"type\":\"array\"}}]}"));
      ("schemanotype", Some (parse "{\"updated\":5,\"tools\":[{\"name\":\"t\",\"inputSchema\":{}}]}"));
      ("onebad", Some (parse ("{\"updated\":5,\"tools\":[" ^ good_tool ^ ",{\"name\":\"x\"}]}")));
      ("instrnum", Some (parse ("{\"updated\":5,\"instructions\":7,\"tools\":[" ^ good_tool ^ "]}")));
      ("skillsnotarr", Some (parse ("{\"updated\":5,\"skills\":{},\"tools\":[" ^ good_tool ^ "]}")));
      ("toolstr", Some (parse "{\"updated\":5,\"tools\":[\"t\"]}"));
    ]
  in
  List.iter
    (fun (name, v) ->
      line
        (Printf.sprintf "decode_%s %s" name
           (retained_canon (Mcp_resilience.decode_saved ~server:"srv" v))))
    decode_cases;
  (* skill decode edges via decode_saved skills array *)
  let skill_cases =
    [
      "{\"uri\":\"s://1\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":\"dynamic\"}";
      "{\"uri\":\"s://2\",\"frontmatter\":{\"name\":\"n\"},\"resources\":\"dynamic\"}";
      "{\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":\"dynamic\"}";
      "{\"uri\":\"s://4\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":\"static\"}";
      "{\"uri\":\"s://5\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"}}";
      "{\"uri\":\"s://6\",\"frontmatter\":[],\"resources\":\"dynamic\"}";
      "{\"uri\":\"s://7\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":3.0}]}";
      "{\"uri\":\"s://8\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":3.5}]}";
      "{\"uri\":\"s://9\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":1e3}]}";
      "{\"uri\":\"s://10\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":-2}]}";
      "{\"uri\":\"s://11\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":9007199254740992}]}";
      "{\"uri\":\"s://12\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":9007199254740991}]}";
      "{\"uri\":\"s://13\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[{\"uri\":\"f\",\"digest\":\"d\",\"size\":\"3\"}]}";
      "{\"uri\":\"s://14\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[\"x\"]}";
      "{\"uri\":\"s://15\",\"frontmatter\":{\"name\":\"n\",\"description\":\"d\"},\"resources\":[]}";
      "\"str\"";
      "42";
    ]
  in
  List.iteri
    (fun i entry ->
      let v =
        parse
          ("{\"updated\":5,\"tools\":[],\"skills\":[" ^ entry ^ "]}")
      in
      line
        (Printf.sprintf "skill %d %s" i
           (retained_canon
              (Mcp_resilience.decode_saved ~server:"srv" (Some v)))))
    skill_cases;
  (* tool_of_json direct *)
  let tool_cases =
    [
      "{\"name\":\"t\",\"title\":5,\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":[],\"annotations\":{\"a\":1},\"_meta\":\"x\"}";
      "{\"name\":\"t\",\"inputSchema\":{\"type\":\"object\",\"extra\":[1,2]}}";
      "{\"name\":7,\"inputSchema\":{\"type\":\"object\"}}";
      "[]";
      "{\"name\":\"t\",\"inputSchema\":{\"type\":\"object\"},\"description\":null}";
    ]
  in
  List.iteri
    (fun i text ->
      let v = parse text in
      let out =
        match Mcp_resilience.tool_of_json ~server:"srv" v with
        | Some t -> tool_canon t
        | None -> "NONE"
      in
      line (Printf.sprintf "tool %d %s" i out))
    tool_cases;
  (* prune *)
  Sqlite_store.now_ref := 1700000000000;
  Sqlite_store.exec_log := [];
  Mcp_resilience.prune ();
  line ("prune1 " ^ esc (List.hd !Sqlite_store.exec_log));
  Sqlite_store.now_ref := 1000;
  Sqlite_store.exec_log := [];
  Mcp_resilience.prune ();
  line ("prune2 " ^ esc (List.hd !Sqlite_store.exec_log))
