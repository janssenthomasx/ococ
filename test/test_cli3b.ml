open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> failwith text

let diagnostics_of text =
  Config_load.normalize_legacy (parse text)

let has_path diagnostics path =
  List.exists (fun (d : Config.diagnostic) -> d.path = path) diagnostics

let () =
  (* experimental deep leaves *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"experimental":{"todo":"yes","machines":true,"subagent_depth":-1,"video_generate":{"model":"p/m","duration":0},"image_generate":true,"location_idle_timeout":5,"machine_relays":["ftp://x"],"unknown_key":1}}|}
  in
  check "exp todo diag" (has_path diagnostics [ "experimental"; "todo" ]);
  check "exp depth diag"
    (has_path diagnostics [ "experimental"; "subagent_depth" ]);
  check "exp video diag"
    (has_path diagnostics [ "experimental"; "video_generate" ]);
  check "exp idle diag"
    (has_path diagnostics [ "experimental"; "location_idle_timeout" ]);
  check "exp relays diag"
    (has_path diagnostics [ "experimental"; "machine_relays" ]);
  (match Json.find "experimental" normalized with
   | Some exp ->
       check "exp sibling kept"
         (Json.find "machines" exp = Some (Json.Bool true));
       check "exp unknown stripped" (Json.find "unknown_key" exp = None)
   | None -> failwith "experimental");
  (* agents: decodeMap drops the whole entry on any invalid
     field (color alone is caught silently) *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"agents":{"build":{"mode":"bogus","steps":0,"color":"red","hidden":true,"system":"s"},"bad":5,"coloronly":{"color":"red","hidden":true}}}|}
  in
  check "agent build diag" (has_path diagnostics [ "agents"; "build" ]);
  check "agent bad diag" (has_path diagnostics [ "agents"; "bad" ]);
  check "agent color no diag"
    (not (has_path diagnostics [ "agents"; "coloronly" ]));
  (match Json.find "agents" normalized with
   | Some agents ->
       check "agent build dropped" (Json.find "build" agents = None);
       (match Json.find "coloronly" agents with
        | Some agent ->
            check "agent color dropped silently"
              (Json.find "color" agent = None
               && Json.find "hidden" agent = Some (Json.Bool true))
        | None -> failwith "coloronly")
   | None -> failwith "agents");
  (* providers: decodeMap drops the whole entry on any invalid
     field or model *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"providers":{"p":{"env":"KEY","headers":{"a":1},"discovery":{"format":"bogus"},"models":{"m":{"releaseDate":"Jan","limit":{"context":-5,"output":10},"cost":{"input":"x"}},"bad":5}},"ok":{"name":"Ok"}}}|}
  in
  check "provider p diag" (has_path diagnostics [ "providers"; "p" ]);
  (match Json.find "providers" normalized with
   | Some providers ->
       check "provider p dropped" (Json.find "p" providers = None);
       check "provider ok kept" (Json.find "ok" providers <> None)
   | None -> failwith "providers");
  (* valid deep values survive *)
  let _, diagnostics =
    diagnostics_of
      {|{"experimental":{"todo":true,"subagent_depth":2,"machine_relays":false},"agents":{"a":{"mode":"primary","color":"#a1b2c3","steps":3}},"providers":{"p":{"env":["K"],"discovery":{"format":"openai","path":"/v1/models"},"models":{"m":{"cost":{"input":1,"output":2},"limit":{"context":100}}}}}}|}
  in
  check "valid deep no diag" (diagnostics = []);
  print_endline "test_cli3b ok"
