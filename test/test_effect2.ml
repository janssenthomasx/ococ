open Ocaml_opencode_lib

(* Typed RPC validation through an OCaml plugin: the plugin
   validates inputs/outputs itself and reports the reserved
   rpc.* failure types (core/src/rpc.ts) plus declared error
   types with data. (This file previously exercised the JS
   Effect runtime inside the deleted JS plugin host.) *)

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

let () =
  let dir = Filename.temp_file "effect2" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let plugin =
    compile_plugin ~dir ~name:"typed_plugin"
      {|open Plugin_sdk

let number_field name input =
  match Json.find name input with
  | Some (Json.Number text) -> float_of_string_opt text
  | _ -> None

let int_json value =
  Json.Number (string_of_int (int_of_float value))

let () =
  serve_server
    { (default_server ~id:"test.effect2") with
      rpcs =
        [ { id = "test.typed";
            methods = [ "add"; "badOut"; "json"; "standard" ] } ];
      on_load =
        (fun _ ->
          emit_rpc_event ~rpc_id:"test.typed" ~name:"counted"
            (Json.Object [ ("n", Json.Number "1") ]);
          Ok ());
      on_rpc =
        (fun ~rpc_id:_ ~method_name input ->
          match method_name with
          | "add" -> (
              match (number_field "a" input, number_field "b" input) with
              | Some a, Some b ->
                  if a < 0. then
                    Error
                      (rpc_error
                         ~data:(Json.Object [ ("a", int_json a) ])
                         "add.negative" "negative")
                  else
                    Ok (Json.Object [ ("sum", int_json (a +. b)) ])
              | _ ->
                  Error (rpc_error "rpc.invalid_input" "Invalid RPC input"))
          | "badOut" ->
              (* handler result fails its declared output shape *)
              Error (rpc_error "rpc.invalid_output" "Invalid RPC output")
          | "json" -> (
              match Json.find "name" input with
              | Some (Json.String name) ->
                  Ok (Json.Object [ ("hello", Json.String name) ])
              | _ ->
                  Error (rpc_error "rpc.invalid_input" "Invalid RPC input"))
          | "standard" -> (
              match number_field "x" input with
              | Some x -> Ok (Json.Object [ ("x", int_json (x *. 2.)) ])
              | None ->
                  Error (rpc_error "rpc.invalid_input" "x must be number"))
          | _ -> Error (rpc_error "rpc.internal" "RPC call failed")) }
|};
  in
  let host =
    match Plugin_js.spawn_ocaml ~program:plugin () with
    | Ok host -> host
    | Error message -> failwith ("spawn: " ^ message)
  in
  (match Plugin_js.load host ~path:plugin with
   | Ok loaded -> check "typed rpcs" (loaded.rpcs = [ "test.typed" ])
   | Error message -> failwith ("typed load: " ^ message));
  let call method_name input =
    Plugin_js.rpc_call host ~rpc_id:"test.typed" ~method_name ~input
  in
  (match
     call "add"
       (Json.Object [ ("a", Json.Number "2"); ("b", Json.Number "3") ])
   with
   | Ok result -> check "rpc add" (Json.find "sum" result = Some (Json.Number "5"))
   | Error failure -> failwith ("rpc add: " ^ failure.message));
  (match call "add" (Json.Object [ ("a", Json.String "x") ]) with
   | Error failure ->
       check "rpc invalid_input" (failure.type_ = "rpc.invalid_input")
   | Ok _ -> failwith "rpc invalid_input expected");
  (match
     call "add"
       (Json.Object [ ("a", Json.Number "-1"); ("b", Json.Number "3") ])
   with
   | Error failure ->
       check "rpc declared typed error"
         (failure.type_ = "add.negative"
         && failure.data
            = Some (Json.Object [ ("a", Json.Number "-1") ]))
   | Ok _ -> failwith "rpc declared error expected");
  (match call "badOut" (Json.Object []) with
   | Error failure ->
       check "rpc invalid_output" (failure.type_ = "rpc.invalid_output")
   | Ok _ -> failwith "rpc invalid_output expected");
  (match call "json" (Json.Object []) with
   | Error failure ->
       check "rpc json invalid_input" (failure.type_ = "rpc.invalid_input")
   | Ok _ -> failwith "rpc json invalid_input expected");
  (match
     call "json" (Json.Object [ ("name", Json.String "bob") ])
   with
   | Ok result ->
       check "rpc json ok" (Json.find "hello" result = Some (Json.String "bob"))
   | Error failure -> failwith ("rpc json: " ^ failure.message));
  (match call "standard" (Json.Object [ ("x", Json.String "no") ]) with
   | Error failure ->
       check "rpc standard invalid_input"
         (failure.type_ = "rpc.invalid_input"
         && failure.message = "x must be number")
   | Ok _ -> failwith "rpc standard invalid_input expected");
  Plugin_js.shutdown host;
  print_endline "test_effect2 ok"
