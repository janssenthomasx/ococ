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
       check "exp unknown kept" (Json.find "unknown_key" exp <> None)
   | None -> failwith "experimental");
  (* agents deep leaves; bad color drops leaf only *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"agents":{"build":{"mode":"bogus","steps":0,"color":"red","hidden":true,"system":"s"},"bad":5}}|}
  in
  check "agent mode diag" (has_path diagnostics [ "agents"; "build"; "mode" ]);
  check "agent steps diag"
    (has_path diagnostics [ "agents"; "build"; "steps" ]);
  check "agent color diag"
    (has_path diagnostics [ "agents"; "build"; "color" ]);
  check "agent bad diag" (has_path diagnostics [ "agents"; "bad" ]);
  (match Json.find "agents" normalized with
   | Some agents -> (
       match Json.find "build" agents with
       | Some build ->
           check "agent sibling kept"
             (Json.find "hidden" build = Some (Json.Bool true))
       | None -> failwith "build")
   | None -> failwith "agents");
  (* providers deep leaves incl. models/limit/cost/discovery *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"providers":{"p":{"env":"KEY","headers":{"a":1},"discovery":{"format":"bogus"},"models":{"m":{"releaseDate":"Jan","limit":{"context":-5,"output":10},"cost":{"input":"x"}},"bad":5}}}}|}
  in
  check "provider env diag" (has_path diagnostics [ "providers"; "p"; "env" ]);
  check "provider headers diag"
    (has_path diagnostics [ "providers"; "p"; "headers" ]);
  check "provider discovery diag"
    (has_path diagnostics [ "providers"; "p"; "discovery" ]);
  check "model releaseDate diag"
    (has_path diagnostics [ "providers"; "p"; "models"; "m"; "releaseDate" ]);
  check "model limit diag"
    (has_path diagnostics
       [ "providers"; "p"; "models"; "m"; "limit"; "context" ]);
  check "model cost diag"
    (has_path diagnostics [ "providers"; "p"; "models"; "m"; "cost" ]);
  check "model bad diag"
    (has_path diagnostics [ "providers"; "p"; "models"; "bad" ]);
  (match Json.find "providers" normalized with
   | Some providers -> (
       match Json.find "p" providers with
       | Some p -> (
           match Json.find "models" p with
           | Some models -> (
               match Json.find "m" models with
               | Some m -> (
                   match Json.find "limit" m with
                   | Some limit ->
                       check "limit sibling kept"
                         (Json.find "output" limit
                          = Some (Json.Number "10"))
                   | None -> failwith "limit")
               | None -> failwith "m")
           | None -> failwith "models")
       | None -> failwith "p")
   | None -> failwith "providers");
  (* valid deep values survive *)
  let _, diagnostics =
    diagnostics_of
      {|{"experimental":{"todo":true,"subagent_depth":2,"machine_relays":false},"agents":{"a":{"mode":"primary","color":"#a1b2c3","steps":3}},"providers":{"p":{"env":["K"],"discovery":{"format":"openai","path":"/v1/models"},"models":{"m":{"cost":{"input":1,"output":2},"limit":{"context":100}}}}}}|}
  in
  check "valid deep no diag" (diagnostics = []);
  print_endline "test_cli3b ok"
