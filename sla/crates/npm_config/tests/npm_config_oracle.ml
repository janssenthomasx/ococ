let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let rec json_canon = function
  | Json.Null -> "null"
  | Json.Bool true -> "true"
  | Json.Bool false -> "false"
  | Json.Number n -> "num:" ^ esc n
  | Json.String s -> "str:" ^ esc s
  | Json.Array items -> "[" ^ String.concat "," (List.map json_canon items) ^ "]"
  | Json.Object _ -> "{}"

let config_canon config =
  "["
  ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ json_canon v) config)
  ^ "]"

let write_file path content =
  let ch = open_out path in
  output_string ch content;
  close_out ch

let fresh_dir path =
  (try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  path

let () =
  let cases =
    [
      "";
      "registry=https://registry.example.test/\n";
      "# comment\n; other\n\nstrict-ssl=true\n";
      "always-auth\n";
      "save-exact=false\nfund=null\nname = hello world \n";
      "@acme:registry=https://npm.acme.test/\n";
      "ignore-scripts=true\nignore-scripts=false\n";
      "workspaces[]=a\nworkspaces[]=true\nworkspaces[]=b\n";
      "key[]=x\nkey=y\n";
      "key=y\nkey[]=x\n";
      "a-b-c=1\n--x=2\ntrailing-=3\n";
      "registry=https://r.test//\n";
      "registry=\n";
      "  spaced-key  =  value  \nno-equals line\n";
      "[]\n[]=x\na[]=1\n";
      "registry=https://first.test/\nregistry=https://second.test/\n";
    ]
  in
  let dir = fresh_dir "/tmp/ococ-npm-oracle-dir" in
  List.iteri
    (fun i content ->
      write_file (Filename.concat dir ".npmrc") content;
      Printf.printf "N%d config=%s registry=%s\n" i
        (config_canon (Npm_config.load dir))
        (esc (Npm_config.registry dir)))
    cases;
  let missing = fresh_dir "/tmp/ococ-npm-missing-dir" in
  Printf.printf "N16 config=%s registry=%s\n"
    (config_canon (Npm_config.load missing))
    (esc (Npm_config.registry missing))
