(* Oracle for the plugin_sdk SLA port: drives the real
   lib/plugin_sdk.ml + lib/json.ml. One scenario per process
   (argv selects it) so the module-global stash /
   next_reverse_id start fresh, matching a fresh PdkServer.
   Scripted closures mirror the SLA descriptor kinds and
   increment the same counters the harness prints. *)

open Plugin_sdk

let hook_calls = ref 0
let tool_calls = ref 0
let command_calls = ref 0
let rpc_calls = ref 0
let load_calls = ref 0
let event_calls = ref 0
let dispose_calls = ref 0
let artifact_calls = ref 0
let callback_calls = ref 0
let seed = ref (Json.Object [])
let last_event = ref Json.Null
let last_invocation = ref Json.Null

let pr s = print_endline s

let hex_of_string s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf

let hex_decode s =
  let buf = Buffer.create (String.length s / 2) in
  let i = ref 0 in
  while !i + 1 < String.length s do
    let v = int_of_string ("0x" ^ String.sub s !i 2) in
    Buffer.add_char buf (Char.chr v);
    i := !i + 2
  done;
  Buffer.contents buf

(* ---- scripted behavior helpers (mirror SLA kinds) ---- *)

let set_field event key value =
  match event with
  | Json.Object fields ->
      if List.exists (fun (k, _) -> k = key) fields then
        Json.Object
          (List.map (fun (k, v) -> if k = key then (k, value) else (k, v)) fields)
      else Json.Object (fields @ [ (key, value) ])
  | _ -> Json.Object [ (key, value) ]

let drop_field event key =
  match event with
  | Json.Object fields ->
      Json.Object (List.filter (fun (k, _) -> k <> key) fields)
  | _ -> event

let append_field event key value =
  match event with
  | Json.Object fields -> Json.Object (fields @ [ (key, value) ])
  | _ -> Json.Object [ (key, value) ]

let merge input context =
  match (input, context) with
  | Json.Object a, Json.Object b -> Json.Object (a @ b)
  | Json.Object a, _ -> Json.Object a
  | _ -> input

let state_json () =
  Json.Object
    [
      ("hooks", Json.Number (string_of_int !hook_calls));
      ("tools", Json.Number (string_of_int !tool_calls));
      ("commands", Json.Number (string_of_int !command_calls));
      ("rpcs", Json.Number (string_of_int !rpc_calls));
      ("loads", Json.Number (string_of_int !load_calls));
      ("events", Json.Number (string_of_int !event_calls));
      ("disposes", Json.Number (string_of_int !dispose_calls));
      ("artifacts", Json.Number (string_of_int !artifact_calls));
      ("callbacks", Json.Number (string_of_int !callback_calls));
      ("lastEvent", !last_event);
      ("lastInvocation", !last_invocation);
    ]

let store_seed params =
  seed :=
    (match Json.find "state" params with
     | Some s -> s
     | None -> Json.Object [])

let end_line name =
  Printf.printf
    "END %s hooks=%d tools=%d commands=%d rpcs=%d loads=%d events=%d disposes=%d artifacts=%d callbacks=%d\n"
    name !hook_calls !tool_calls !command_calls !rpc_calls !load_calls
    !event_calls !dispose_calls !artifact_calls !callback_calls

let feed lines =
  let path = Filename.temp_file "psdk_oracle" ".ndjson" in
  let oc = open_out path in
  List.iter (fun line -> output_string oc (line ^ "\n")) lines;
  close_out oc;
  let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
  Unix.dup2 fd Unix.stdin;
  Unix.close fd;
  Sys.remove path

let run_server name plugin lines =
  pr ("=== " ^ name);
  feed lines;
  serve_server plugin;
  flush stdout;
  end_line name

let cleanup_calls = ref 0

let run_tui name plugin lines =
  pr ("=== " ^ name);
  feed lines;
  let halted = ref false in
  (try serve_tui plugin with _ -> halted := true);
  flush stdout;
  Printf.printf "END %s cleanups=%d halted=%s\n" name !cleanup_calls
    (if !halted then "true" else "false")

(* ---- units ---- *)

let unit_b64_enc hex =
  pr ("b64enc " ^ hex ^ " " ^ base64_encode (hex_decode hex))

let unit_b64_dec text =
  let dec = base64_decode text in
  pr ("b64dec " ^ hex_of_string text ^ " " ^ hex_of_string dec ^ " "
      ^ base64_encode dec)

let unit_b64 () =
  unit_b64_enc "";
  unit_b64_enc "66";
  unit_b64_enc "666f";
  unit_b64_enc "666f6f";
  unit_b64_enc "666f6f62";
  unit_b64_enc "666f6f6261";
  unit_b64_enc "666f6f626172";
  unit_b64_enc "00fffe";
  unit_b64_enc "68656c6c6f20776f726c64";
  unit_b64_enc "000102030405060708090a0b0c0d0e0f";
  let pat = String.init 100 (fun i -> Char.chr ((i * 37) mod 256)) in
  pr ("b64enc pat100 " ^ base64_encode pat ^ " "
      ^ hex_of_string (base64_decode (base64_encode pat)));
  unit_b64_dec "";
  unit_b64_dec "Zg==";
  unit_b64_dec "Zg";
  unit_b64_dec "Z";
  unit_b64_dec "Zg==Zg==";
  unit_b64_dec "####";
  unit_b64_dec "Z g==";
  unit_b64_dec "Zg==\n";
  unit_b64_dec "QQ=A";
  unit_b64_dec "QQ==QQ==";
  unit_b64_dec "====";
  unit_b64_dec "YQ";
  unit_b64_dec "YQ==YQ";
  unit_b64_dec "aGVsbG8=";
  unit_b64_dec "aGVsbG8";
  unit_b64_dec "****";
  unit_b64_dec "Zg== ";
  unit_b64_dec "Zg==\tZg==";
  unit_b64_dec "Zm9vYmFy";
  unit_b64_dec "Zm9vYmFy====";
  unit_b64_dec "////";
  unit_b64_dec "++++";
  unit_b64_dec "AB";
  unit_b64_dec "ABC";
  unit_b64_dec "ABCD";
  unit_b64_dec "ABCDE";
  unit_b64_dec "\x00\x00\x00\x00";
  unit_b64_dec "Zg==Zg";
  unit_b64_dec "=Zg=";
  unit_b64_dec "ZZZZ"

let unit_int text =
  pr ("int[" ^ text ^ "] "
      ^ (match int_of_string_opt text with
         | Some n -> string_of_int n
         | None -> "None"))

let unit_ints () =
  List.iter unit_int
    [
      "0"; "5"; "+5"; "-5"; " 5"; "5 "; "0x10"; "0X1f"; "-0x10"; "+0x10";
      "0o17"; "0O17"; "0b101"; "0B101"; "1_000"; "_100"; "100_"; "0x_1f";
      "0x1_f"; "0x"; "0b2"; "0o8"; ""; "+"; "-"; "4611686018427387903";
      "4611686018427387904"; "-4611686018427387904"; "-4611686018427387905";
      "0x3fffffffffffffff"; "0x4000000000000000"; "-0x4000000000000000";
      "1e2"; "007"; "0_7"; "1__2"; "0b_1"; "+_5"; "5_"; "0x1p4";
      "0xffffffffffffffff";
      "0b1111111111111111111111111111111111111111111111111111111111111111";
      "0000000000000000000000005"; "9223372036854775807"; "-0"; "0x0";
      "0x7fffffffffffffff"; "0x8000000000000000"; "0x4000000000000001";
      "-0x8000000000000000"; "0o777777777777777777777";
      "0x00000000000000000000000ff";
    ]

let snap_full_state =
  Json.Object
    [
      ( "agent",
        Json.Object
          [
            ( "agents",
              Json.Object
                [
                  ("a1", Json.Object [ ("id", Json.String "a1") ]);
                  ("a2", Json.Object [ ("id", Json.String "a2") ]);
                ] );
            ("default", Json.String "a1");
          ] );
      ( "command",
        Json.Array
          [
            Json.Object
              [ ("name", Json.String "c1"); ("description", Json.String "d1") ];
            Json.Object [ ("name", Json.String "c2") ];
            Json.Number "5";
          ] );
      ( "provider",
        Json.Array
          [
            Json.Object
              [
                ("provider", Json.String "p1");
                ( "models",
                  Json.Object
                    [
                      ( "m1",
                        Json.Object [ ("id", Json.String "m1") ] );
                    ] );
                ("sourceConnection", Json.String "conn1");
              ];
            Json.Object [ ("provider", Json.String "p2") ];
          ] );
      ( "model",
        Json.Object
          [
            ( "models",
              Json.Object
                [
                  ( "p1",
                    Json.Array
                      [ Json.Object [ ("id", Json.String "m1") ] ] );
                  ( "p2",
                    Json.Object
                      [
                        ( "x",
                          Json.Object [ ("id", Json.String "x") ] );
                      ] );
                ] );
            ("defaultModel", Json.String "p1/m1");
          ] );
    ]

let unit_snap name state =
  pr ("snap " ^ name ^ " " ^ Json.to_string (snapshot_of_seed state))

let unit_snaps () =
  unit_snap "empty" (Json.Object []);
  unit_snap "null" Json.Null;
  unit_snap "array" (Json.Array [ Json.Number "1"; Json.Number "2" ]);
  unit_snap "string" (Json.String "x");
  unit_snap "number" (Json.Number "42");
  unit_snap "full" snap_full_state;
  unit_snap "agent-scalar"
    (Json.Object [ ("agent", Json.Number "7") ]);
  unit_snap "agents-array"
    (Json.Object
       [
         ( "agent",
           Json.Object
             [ ("agents", Json.Array [ Json.String "a"; Json.String "b" ]) ]
         );
       ]);
  unit_snap "command-mixed"
    (Json.Object
       [
         ( "command",
           Json.Array
             [
               Json.Number "5";
               Json.String "s";
               Json.Object
                 [ ("name", Json.Number "7"); ("description", Json.Number "8") ];
             ] );
       ]);
  unit_snap "provider-scalar-models"
    (Json.Object
       [
         ( "provider",
           Json.Array
             [
               Json.Object
                 [ ("provider", Json.String "p"); ("models", Json.Number "3") ];
             ] );
       ]);
  unit_snap "model-scalar-models"
    (Json.Object
       [
         ( "model",
           Json.Object [ ("models", Json.String "no") ] );
       ]);
  unit_snap "default-null"
    (Json.Object
       [
         ( "agent",
           Json.Object [ ("agents", Json.Object []); ("default", Json.Null) ]
         );
       ]);
  unit_snap "defaultmodel-false"
    (Json.Object
       [
         ( "model",
           Json.Object [ ("defaultModel", Json.Bool false) ] );
       ]);
  unit_snap "extra-fields"
    (Json.Object
       [
         ("zzz", Json.Number "1");
         ( "agent",
           Json.Object
             [ ("agents", Json.Object []); ("extra", Json.Number "2") ] );
       ]);
  unit_snap "command-object"
    (Json.Object
       [
         ( "command",
           Json.Object
             [
               ("k1", Json.Object [ ("name", Json.String "n1") ]);
               ("k2", Json.Object [ ("name", Json.String "n2") ]);
             ] );
       ])

let unit_rpc_error () =
  let e1 = rpc_error "rpc.internal" "RPC call failed" in
  pr ("rpcerr " ^ e1.type_ ^ " " ^ e1.message ^ " -");
  let e2 =
    rpc_error ~data:(Json.Object [ ("code", Json.Number "7") ]) "my.error"
      "it broke"
  in
  pr ("rpcerr " ^ e2.type_ ^ " " ^ e2.message ^ " "
      ^ (match e2.data with Some v -> Json.to_string v | None -> "-"))

let unit_rpc_events () =
  print_string "rpcevent ";
  emit_rpc_event ~rpc_id:"r1" ~name:"pinged"
    (Json.Object [ ("a", Json.Number "1") ]);
  print_string "rpcevent ";
  emit_rpc_event ~rpc_id:"" ~name:"" Json.Null;
  print_string "rpcevent ";
  emit_rpc_event ~rpc_id:"a.b" ~name:"c" (Json.Array [ Json.Number "1" ])

let unit_exns () =
  pr ("exn " ^ Printexc.to_string (Failure "plain msg"));
  pr ("exn " ^ Printexc.to_string Not_found);
  pr ("exn " ^ Printexc.to_string (Invalid_argument "bad arg"));
  pr ("exn "
      ^ Printexc.to_string
          (Failure "with \"q\" \\ \t\n\r\b\x01\x1f\x7f\x80\xff\x0c"))

let unit_find () =
  let obj =
    Json.Object
      [
        ("a", Json.Number "1");
        ("a", Json.Number "2");
        ("b", Json.String "s");
      ]
  in
  pr ("find-a "
      ^ (match Json.find "a" obj with
         | Some v -> Json.to_string v
         | None -> "-"));
  pr ("stringfield-a "
      ^ (match string_field "a" obj with Some s -> s | None -> "-"));
  pr ("stringfield-b "
      ^ (match string_field "b" obj with Some s -> s | None -> "-"));
  pr ("find-array "
      ^ (match Json.find "a" (Json.Array [ Json.Number "1" ]) with
         | Some v -> Json.to_string v
         | None -> "-"))

let unit_default_load () =
  pr ("defaultload "
      ^ Json.to_string (load_result (default_server ~id:"d0")))

let units () =
  unit_b64 ();
  unit_ints ();
  unit_snaps ();
  unit_rpc_error ();
  unit_rpc_events ();
  unit_exns ();
  unit_find ();
  unit_default_load ()

(* ---- S1: full plugin ---- *)

let s1_plugin : server_plugin =
  {
    id = "p1";
    hooks =
      [
        {
          domain = "tool";
          name = "execute.before";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok (set_field event "seen" (Json.Bool true)));
        };
        {
          domain = "tool";
          name = "execute.before";
          provider_id = Some "prov1";
          run =
            (fun event ->
              incr hook_calls;
              Ok
                (set_field event "n"
                   (Json.Number (string_of_int !hook_calls))));
        };
        {
          domain = "tool";
          name = "execute.before";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok
                (set_field event "cmdCopy"
                   (match Json.find "cmd" event with
                    | Some v -> v
                    | None -> Json.Null)));
        };
        {
          domain = "chat";
          name = "message";
          provider_id = None;
          run =
            (fun _ ->
              incr hook_calls;
              Error "no chat");
        };
        {
          domain = "tool";
          name = "execute.after";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok (drop_field event "tmp"));
        };
        {
          domain = "x";
          name = "raise";
          provider_id = None;
          run =
            (fun _ ->
              incr hook_calls;
              raise (Failure "hook boom"));
        };
        {
          domain = "x";
          name = "host";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              match
                call_host "storage.get"
                  (Json.Object [ ("k", Json.String "v") ])
              with
              | Ok v -> Ok (set_field event "host" v)
              | Error m -> Error m);
        };
        {
          domain = "x";
          name = "emit";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              emit_rpc_event ~rpc_id:"r1" ~name:"pinged" event;
              Ok event);
        };
      ];
    tools =
      [
        {
          name = "echo";
          description = "Echo tool";
          input = Some (Json.Object [ ("type", Json.String "object") ]);
          run =
            (fun ~input ~context ->
              incr tool_calls;
              Ok (merge input context));
        };
        {
          name = "fail";
          description = "Fails";
          input = None;
          run =
            (fun ~input:_ ~context:_ ->
              incr tool_calls;
              Error "tool failed");
        };
        {
          name = "boom";
          description = "Booms";
          input = None;
          run =
            (fun ~input:_ ~context:_ ->
              incr tool_calls;
              raise Not_found);
        };
        {
          name = "host";
          description = "Host tool";
          input = None;
          run =
            (fun ~input:_ ~context:_ ->
              incr tool_calls;
              call_host "storage.list" (Json.Object []));
        };
        {
          name = "field";
          description = "Field tool";
          input = None;
          run =
            (fun ~input ~context:_ ->
              incr tool_calls;
              Ok
                (match Json.find "q" input with
                 | Some v -> v
                 | None -> Json.Null));
        };
      ];
    commands =
      [
        {
          name = "hello";
          description = Some "Say hello";
          run =
            (fun invocation ->
              incr command_calls;
              last_invocation := invocation;
              emit_rpc_event ~rpc_id:"r1" ~name:"greeted" invocation;
              Ok ());
        };
        {
          name = "bad";
          description = None;
          run =
            (fun invocation ->
              incr command_calls;
              last_invocation := invocation;
              Error "cmd bad");
        };
        {
          name = "hostcmd";
          description = None;
          run =
            (fun invocation ->
              incr command_calls;
              last_invocation := invocation;
              match call_host "reload" Json.Null with
              | Ok _ -> Ok ()
              | Error m -> Error m);
        };
      ];
    rpcs =
      [
        { id = "r1"; methods = [ "get"; "fail"; "boom"; "state"; "host"; "emit" ] };
        { id = "r2"; methods = [] };
      ];
    transforms = (fun () -> snapshot_of_seed !seed);
    artifact_providers =
      [
        {
          id = "art1";
          name = "Art One";
          capabilities = [ "read"; "write" ];
          audiences = [ "server" ];
          default_audience = "server";
          prompt = "Do art";
          has_read = true;
          run =
            (fun ~op ~input ->
              incr artifact_calls;
              Ok
                (Json.Object
                   [ ("op", Json.String op); ("input", input) ]));
        };
        {
          id = "art2";
          name = "B64";
          capabilities = [];
          audiences = [];
          default_audience = "";
          prompt = "";
          has_read = false;
          run =
            (fun ~op:_ ~input ->
              incr artifact_calls;
              match Json.find "bytesBase64" input with
              | Some (Json.String s) ->
                  let dec = base64_decode s in
                  Ok
                    (Json.Object
                       [
                         ("hex", Json.String (hex_of_string dec));
                         ("reencoded", Json.String (base64_encode dec));
                       ])
              | _ -> Error "missing bytes");
        };
      ];
    artifact_default = Some "art1";
    vcs_providers =
      [
        {
          id = "git";
          name = Some "Git";
          has_init = true;
          has_base = true;
          run =
            (fun ~op:_ ~input:_ ~abort_after_ms ->
              incr callback_calls;
              match abort_after_ms with
              | Some a when a < 100 -> Error "aborted"
              | _ ->
                  Ok (Json.Object [ ("branch", Json.String "main") ]));
        };
      ];
    vcs_default = Some "git";
    worktree_providers =
      [
        {
          id = "wt";
          name = None;
          has_init = false;
          has_base = false;
          run =
            (fun ~op ~input ~abort_after_ms ->
              incr callback_calls;
              Ok
                (Json.Object
                   [
                     ("op", Json.String op);
                     ("input", input);
                     ( "abort",
                       match abort_after_ms with
                       | Some n -> Json.Number (string_of_int n)
                       | None -> Json.Null );
                   ]));
        };
      ];
    worktree_default = None;
    on_load =
      (fun params ->
        incr load_calls;
        store_seed params;
        match
          call_host "storage.get" (Json.Object [ ("k", Json.String "seed") ])
        with
        | Ok _ -> Ok ()
        | Error m -> Error m);
    on_rpc =
      (fun ~rpc_id:_ ~method_name input ->
        incr rpc_calls;
        match method_name with
        | "get" -> Ok input
        | "fail" ->
            Error
              (rpc_error
                 ~data:(Json.Object [ ("code", Json.Number "7") ])
                 "my.error" "it broke")
        | "boom" -> raise (Failure "rpc boom")
        | "state" -> Ok (state_json ())
        | "host" -> (
            match
              call_host "storage.get" (Json.Object [ ("k", Json.String "x") ])
            with
            | Ok v -> Ok v
            | Error m -> Error (rpc_error "host.error" m))
        | "emit" ->
            emit_rpc_event ~rpc_id:"r1" ~name:"fromRpc" input;
            Ok Json.Null
        | _ -> Error (rpc_error "rpc.internal" "RPC call failed"));
    on_event =
      (fun event ->
        incr event_calls;
        last_event := event;
        emit_rpc_event ~rpc_id:"r1" ~name:"seen" event);
    on_dispose =
      (fun () ->
        incr dispose_calls;
        emit_rpc_event ~rpc_id:"r1" ~name:"bye" Json.Null);
  }

let s1_lines =
  [
    "{\"id\":1,\"method\":\"ping\"}";
    "{\"id\":\"L1\",\"method\":\"load\",\"params\":{\"path\":\"/p\",\"options\":{},\"location\":{},\"state\":{\"agent\":{\"agents\":{\"a1\":{\"id\":\"a1\"},\"a2\":{\"id\":\"a2\"}},\"default\":\"a1\"},\"command\":[{\"name\":\"c1\",\"description\":\"d1\"},{\"name\":\"c2\"},5],\"provider\":[{\"provider\":\"p1\",\"models\":{\"m1\":{\"id\":\"m1\"}},\"sourceConnection\":\"conn1\"},{\"provider\":\"p2\"}],\"model\":{\"models\":{\"p1\":[{\"id\":\"m1\"}],\"p2\":{\"x\":{\"id\":\"x\"}}},\"defaultModel\":\"p1/m1\"}}}}";
    "{\"id\":99,\"method\":\"ping\"}";
    "{\"reverse_id\":2,\"result\":\"wrong\"}";
    "{\"reverse_id\":1,\"result\":{\"seeded\":true}}";
    "{\"id\":2,\"method\":\"hook\",\"params\":{\"domain\":\"tool\",\"name\":\"execute.before\",\"providerID\":\"prov1\",\"event\":{\"cmd\":\"ls\",\"tmp\":1}}}";
    "{\"id\":3,\"method\":\"hook\",\"params\":{\"domain\":\"tool\",\"name\":\"execute.before\",\"event\":{}}}";
    "{\"id\":4,\"method\":\"hook\",\"params\":{\"domain\":\"tool\",\"name\":\"execute.before\",\"providerID\":42,\"event\":{\"cmd\":5}}}";
    "{\"id\":5,\"method\":\"hook\",\"params\":{\"domain\":\"chat\",\"name\":\"message\",\"event\":{}}}";
    "{\"id\":6,\"method\":\"hook\",\"params\":{\"domain\":\"nope\",\"name\":\"nah\"}}";
    "{\"id\":7,\"method\":\"hook\",\"params\":{\"domain\":\"x\",\"name\":\"raise\",\"event\":{}}}";
    "{\"id\":8,\"method\":\"hook\",\"params\":{\"domain\":\"x\",\"name\":\"host\",\"event\":{}}}";
    "{\"reverse_id\":2,\"error\":\"host denied\"}";
    "{\"id\":9,\"method\":\"hook\",\"params\":{\"domain\":\"x\",\"name\":\"host\",\"event\":{\"a\":1}}}";
    "not json at all";
    "{\"reverse_id\":3,\"result\":[1,2]}";
    "{\"id\":10,\"method\":\"hook\",\"params\":{\"domain\":\"x\",\"name\":\"emit\",\"event\":{\"e\":1}}}";
    "{\"id\":11,\"method\":\"tool\",\"params\":{\"name\":\"echo\",\"input\":{\"a\":1},\"context\":{\"b\":2}}}";
    "{\"id\":12,\"method\":\"tool\",\"params\":{\"name\":\"echo\"}}";
    "{\"id\":13,\"method\":\"tool\",\"params\":{\"name\":\"missing\"}}";
    "{\"id\":14,\"method\":\"tool\",\"params\":{\"name\":\"fail\"}}";
    "{\"id\":15,\"method\":\"tool\",\"params\":{\"name\":\"boom\"}}";
    "{\"id\":16,\"method\":\"tool\",\"params\":{\"name\":\"host\"}}";
    "{\"reverse_id\":4}";
    "{\"id\":17,\"method\":\"tool\",\"params\":{\"name\":\"field\",\"input\":{\"q\":\"hi\"}}}";
    "{\"id\":18,\"method\":\"tool\",\"params\":{\"name\":\"field\",\"input\":{}}}";
    "{\"id\":19,\"method\":\"command_execute\",\"params\":{\"name\":\"hello\",\"invocation\":{\"args\":\"x\"}}}";
    "{\"id\":20,\"method\":\"command_execute\",\"params\":{\"name\":\"bad\"}}";
    "{\"id\":21,\"method\":\"command_execute\",\"params\":{\"name\":\"nope\"}}";
    "{\"id\":22,\"method\":\"command_execute\",\"params\":{\"name\":\"hostcmd\"}}";
    "{\"reverse_id\":5,\"error\":5}";
    "{\"id\":23,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"art1\",\"op\":\"read\",\"input\":{\"path\":\"/f\"}}}";
    "{\"id\":24,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"art2\",\"op\":\"create\",\"input\":{\"bytesBase64\":\"aGVsbG8=\"}}}";
    "{\"id\":25,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"art2\",\"op\":\"create\",\"input\":{\"bytesBase64\":\"QQ=A\"}}}";
    "{\"id\":26,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"art2\",\"op\":\"create\",\"input\":{\"other\":1}}}";
    "{\"id\":27,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"ghost\",\"op\":\"read\"}}";
    "{\"id\":28,\"method\":\"artifact_call\",\"params\":{\"op\":\"read\"}}";
    "{\"id\":29,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"git\",\"op\":\"status\",\"abortAfterMs\":50}}";
    "{\"id\":30,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"git\",\"op\":\"status\",\"abortAfterMs\":150}}";
    "{\"id\":31,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"git\",\"op\":\"status\",\"abortAfterMs\":1e2}}";
    "{\"id\":32,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"git\",\"op\":\"status\",\"abortAfterMs\":-5}}";
    "{\"id\":33,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"git\",\"op\":\"status\",\"abortAfterMs\":4611686018427387903}}";
    "{\"id\":34,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"git\",\"op\":\"status\",\"abortAfterMs\":4611686018427387904}}";
    "{\"id\":35,\"method\":\"worktree_call\",\"params\":{\"providerID\":\"wt\",\"op\":\"list\",\"input\":{\"x\":1},\"abortAfterMs\":7}}";
    "{\"id\":36,\"method\":\"worktree_call\",\"params\":{\"providerID\":\"git\",\"op\":\"list\"}}";
    "{\"id\":37,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"nope\",\"op\":\"status\"}}";
    "{\"id\":38,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"get\",\"input\":{\"q\":1}}}";
    "{\"id\":39,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"fail\"}}";
    "{\"id\":40,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"boom\"}}";
    "{\"id\":41,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"nope\"}}";
    "{\"id\":42,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"ghost\",\"method\":\"get\"}}";
    "{\"id\":43,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r2\",\"method\":\"get\"}}";
    "{\"id\":44,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"state\"}}";
    "{\"id\":45,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"host\"}}";
    "{\"reverse_id\":6,\"result\":\"hv\"}";
    "{\"id\":46,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"emit\",\"input\":{\"d\":1}}}";
    "{\"id\":47,\"method\":\"rpc_call\"}";
    "{\"id\":48,\"method\":\"emit_event\",\"params\":{\"event\":{\"kind\":\"tick\"}}}";
    "{\"id\":49,\"method\":\"emit_event\",\"params\":{}}";
    "{\"id\":50,\"method\":\"frobnicate\"}";
    "{\"id\":51}";
    "{\"id\":52,\"method\":5}";
    "[1,2]";
    "\"str\"";
    "42";
    "null";
    "{\"id\":\"abc\",\"method\":\"ping\"}";
    "{\"id\":{\"nested\":true},\"method\":\"ping\"}";
    "{\"method\":\"ping\"}";
    "{\"id\":1.50,\"method\":\"ping\"}";
    "{\"id\":53,\"method\":\"dispose\"}";
    "{\"id\":54,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r1\",\"method\":\"get\"}}";
    "{\"id\":55,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"ghost\",\"method\":\"get\"}}";
    "{\"id\":56,\"method\":\"ping\"}";
    "{\"id\":57,\"method\":\"dispose\"}";
    "{\"id\":58,\"method\":\"load\",\"params\":{}}";
    "{\"reverse_id\":7,\"result\":null}";
    "{\"id\":60,\"method\":\"tool\",\"params\":{\"name\":\"echo\",\"input\":{\"z\":0},\"context\":{}}}";
    "{\"id\":61,\"method\":\"hook\",\"params\":{\"domain\":\"tool\",\"name\":\"execute.before\",\"event\":{\"cmd\":\"final\"}}}";
  ]

(* ---- S2 ---- *)

let s2_lines =
  [
    "{\"id\":0,\"method\":\"load\",\"params\":{\"path\":\"/x\"}}";
    "{\"id\":1,\"method\":\"ping\"}";
    "{\"id\":2,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r\",\"method\":\"m\",\"input\":1}}";
    "{\"id\":3,\"method\":\"emit_event\",\"params\":{\"event\":{\"a\":1}}}";
    "{\"id\":4,\"method\":\"dispose\"}";
    "garbage{";
    "{\"id\":5,\"method\":\"ping\"}";
  ]

(* ---- S3 ---- *)

let s3_plugin : server_plugin =
  {
    (default_server ~id:"s3") with
    rpcs = [ { id = "r"; methods = [ "m"; "n" ] } ];
    on_rpc =
      (fun ~rpc_id:_ ~method_name _ ->
        incr rpc_calls;
        match method_name with
        | "m" -> Ok (Json.Bool true)
        | _ -> Error (rpc_error "rpc.internal" "RPC call failed"));
    on_load =
      (fun _ ->
        incr load_calls;
        Error "load denied");
    transforms = (fun () -> raise (Failure "tf boom"));
    on_event =
      (fun event ->
        incr event_calls;
        last_event := event);
    on_dispose = (fun () -> incr dispose_calls);
  }

let s3_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{}}";
    "{\"id\":2,\"method\":\"ping\"}";
    "{\"id\":3,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r\",\"method\":\"m\"}}";
    "{\"id\":4,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r\",\"method\":\"n\"}}";
    "{\"id\":5,\"method\":\"load\"}";
    "{\"id\":6,\"method\":\"emit_event\",\"params\":{\"event\":[1]}}";
    "{\"id\":7,\"method\":\"dispose\"}";
  ]

(* ---- S4 ---- *)

let s4a_plugin : server_plugin =
  {
    (default_server ~id:"s4a") with
    on_load =
      (fun _ ->
        incr load_calls;
        raise (Invalid_argument "bad load"));
  }

let s4a_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{}}";
    "{\"id\":2,\"method\":\"ping\"}";
    "{\"id\":3,\"method\":\"load\",\"params\":{\"state\":{}}}";
  ]

let s4b_plugin : server_plugin =
  {
    (default_server ~id:"s4b") with
    on_load =
      (fun _ ->
        incr load_calls;
        Ok ());
    transforms = (fun () -> raise (Failure "tf boom"));
  }

let s4b_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{}}";
    "{\"id\":2,\"method\":\"ping\"}";
    "{\"id\":3,\"method\":\"tool\",\"params\":{\"name\":\"x\"}}";
  ]

(* ---- S5 ---- *)

let s5a_plugin : server_plugin =
  {
    (default_server ~id:"s5a") with
    on_load =
      (fun _ ->
        incr load_calls;
        match call_host "m" Json.Null with
        | Ok _ -> Ok ()
        | Error m -> Error m);
  }

let s5a_lines = [ "{\"id\":1,\"method\":\"load\",\"params\":{}}" ]

let s5b_plugin : server_plugin =
  {
    (default_server ~id:"s5b") with
    on_load =
      (fun _ ->
        incr load_calls;
        Ok ());
    tools =
      [
        {
          name = "host";
          description = "Host";
          input = None;
          run =
            (fun ~input:_ ~context:_ ->
              incr tool_calls;
              call_host "m" Json.Null);
        };
      ];
  }

let s5b_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{}}";
    "{\"id\":2,\"method\":\"tool\",\"params\":{\"name\":\"host\"}}";
    "{\"reverse_id\":9,\"result\":1}";
  ]

(* ---- S6 ---- *)

let s6_plugin : server_plugin =
  {
    (default_server ~id:"s6") with
    on_load =
      (fun _ ->
        incr load_calls;
        match call_host "boot" (Json.Object []) with
        | Ok _ -> Ok ()
        | Error m -> Error m);
    hooks =
      [
        {
          domain = "x";
          name = "host";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              match call_host "h" Json.Null with
              | Ok v -> Ok (set_field event "host" v)
              | Error m -> Error m);
        };
      ];
    tools =
      [
        {
          name = "host";
          description = "Host";
          input = None;
          run =
            (fun ~input:_ ~context:_ ->
              incr tool_calls;
              call_host "t" Json.Null);
        };
      ];
    rpcs = [ { id = "r"; methods = [ "state" ] } ];
    on_rpc =
      (fun ~rpc_id:_ ~method_name _ ->
        incr rpc_calls;
        match method_name with
        | "state" -> Ok (state_json ())
        | _ -> Error (rpc_error "rpc.internal" "RPC call failed"));
  }

let s6_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{}}";
    "{\"id\":10,\"method\":\"ping\"}";
    "{\"id\":11,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r\",\"method\":\"state\"}}";
    "{\"reverse_id\":1,\"result\":null}";
    "{\"id\":20,\"method\":\"hook\",\"params\":{\"domain\":\"x\",\"name\":\"host\",\"event\":{}}}";
    "{\"id\":21,\"method\":\"tool\",\"params\":{\"name\":\"host\"}}";
    "{\"reverse_id\":2,\"result\":\"hr\"}";
    "{\"reverse_id\":3,\"result\":\"tr\"}";
    "{\"id\":22,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r\",\"method\":\"state\"}}";
  ]

(* ---- S7 ---- *)

let s7_plugin : server_plugin =
  {
    (default_server ~id:"s7") with
    on_load =
      (fun _ ->
        incr load_calls;
        Ok ());
    tools =
      [
        {
          name = "echo";
          description = "Echo";
          input = None;
          run =
            (fun ~input ~context:_ ->
              incr tool_calls;
              Ok input);
        };
      ];
  }

let deep_line depth =
  "{\"id\":" ^ String.make depth '[' ^ "1" ^ String.make depth ']'
  ^ ",\"method\":\"ping\"}"

let s7_lines =
  [
    "{\"id\":1,\"id\":2,\"method\":\"ping\"}";
    "{\"id\":3, /*c*/ \"method\":\"ping\",}";
    "{\"id\":4,\"method\":\"tool\",\"params\":{\"name\":\"echo\",\"input\":{\"a\":1,\"a\":2,\"b\":[1,2,],\"c\":\"A\\u00e9\\ud83d\\ude00\",\"d\":1e999,\"e\":-0,\"f\":0.5e+2,\"g\":\"\\u0001\\u001f\",\"h\":\"\\ud800\",\"i\":\"\\ud83d\\ude00\"}}}";
    "{\"id\":5,\"method\":\"tool\",\"params\":{\"name\":\"echo\",\"input\":\"line\\nbreak\\ttab\\\"q\\\"\\\\\"}}";
    "{\"id\":6,\"method\":\"ping\",\"params\":null}";
    "{\"id\":7,\"method\":\"tool\",\"params\":\"str\"}";
    "{\"id\":8,\"method\":\"tool\",\"params\":{\"name\":\"echo\",\"input\":{\"deep\":[[[[[[[[[[\"x\"]]]]]]]]]]]}}}";
    deep_line 512;
    "{\"id\":9,\"method\":\"ping\"}";
  ]

let s7b_lines =
  [
    "{\"id\":1,\"method\":\"ping\"}";
    deep_line 513;
    "{\"id\":2,\"method\":\"ping\"}";
  ]

let s7c_lines =
  [ "{\"id\":1,\"method\":\"ping\"}"; ""; "{\"id\":2,\"method\":\"ping\"}" ]

(* ---- TUI ---- *)

let t1_plugin : tui_plugin =
  {
    id = "tui1";
    commands =
      [
        {
          key = "k1";
          id = Some "cmd.one";
          title = Some "One";
          description = Some "First";
          slash_name = Some "one";
          run = (fun _ -> Ok [ "hi"; "there" ]);
        };
        {
          key = "k2";
          id = None;
          title = None;
          description = None;
          slash_name = None;
          run =
            (fun input ->
              Ok [ (match input with Some s -> s | None -> "<none>") ]);
        };
        {
          key = "k3";
          id = Some "";
          title = Some "";
          description = Some "";
          slash_name = Some "";
          run = (fun _ -> Error "nope");
        };
        {
          key = "k4";
          id = None;
          title = None;
          description = None;
          slash_name = None;
          run = (fun _ -> Ok []);
        };
      ];
    toasts = [ "welcome" ];
    slots = [ "sidebar" ];
    slot_texts = [ ("sidebar", "/p", "Hello"); ("footer", "/q", "Bye") ];
    on_cleanup = (fun () -> incr cleanup_calls);
  }

let t1_lines =
  [
    "{\"type\":\"dispatch\",\"id\":\"k1\",\"input\":\"x\"}";
    "{\"type\":\"dispatch\",\"id\":\"cmd.one\"}";
    "{\"type\":\"dispatch\",\"id\":\"one\"}";
    "{\"type\":\"dispatch\",\"id\":\"k2\"}";
    "{\"type\":\"dispatch\",\"id\":\"k2\",\"input\":\"yo\"}";
    "{\"type\":\"dispatch\",\"id\":\"k2\",\"input\":5}";
    "{\"type\":\"dispatch\",\"id\":\"ghost\"}";
    "{\"type\":\"dispatch\"}";
    "{\"type\":\"dispatch\",\"id\":5}";
    "{\"type\":\"dispatch\",\"id\":\"k4\"}";
    "{\"type\":\"slot_render\"}";
    "{\"type\":\"unknown\"}";
    "{}";
    "junk line here";
    "{\"type\":\"dispatch\",\"id\":\"k1\"}";
    "{\"type\":\"cleanup\"}";
    "{\"type\":\"dispatch\",\"id\":\"k1\"}";
  ]

let t2_plugin : tui_plugin =
  {
    id = "tui2";
    commands =
      [
        {
          key = "k1";
          id = None;
          title = None;
          description = None;
          slash_name = None;
          run = (fun _ -> raise (Failure "tui boom"));
        };
      ];
    toasts = [];
    slots = [];
    slot_texts = [];
    on_cleanup = (fun () -> incr cleanup_calls);
  }

let t2_lines =
  [
    "{\"type\":\"dispatch\",\"id\":\"k1\"}";
    "{\"type\":\"dispatch\",\"id\":\"k1\"}";
  ]

let t3_plugin : tui_plugin =
  {
    id = "tui3";
    commands = [];
    toasts = [];
    slots = [];
    slot_texts = [];
    on_cleanup =
      (fun () ->
        incr cleanup_calls;
        raise Not_found);
  }

let t3_lines =
  [
    "{\"type\":\"slot_render\"}";
    "{\"type\":\"cleanup\"}";
    "{\"type\":\"slot_render\"}";
  ]

let t4_plugin : tui_plugin =
  {
    id = "tui4";
    commands =
      [
        {
          key = "k1";
          id = None;
          title = None;
          description = None;
          slash_name = None;
          run = (fun _ -> Ok [ "a" ]);
        };
      ];
    toasts = [];
    slots = [];
    slot_texts = [];
    on_cleanup = (fun () -> incr cleanup_calls);
  }

let t4_lines = [ "{\"type\":\"dispatch\",\"id\":\"k1\"}" ]

(* ---- S8 ---- *)

let s8_plugin : server_plugin =
  {
    id = "s8";
    hooks =
      [
        {
          domain = "tool";
          name = "execute.after";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok (drop_field event "tmp"));
        };
        {
          domain = "a";
          name = "ident";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok event);
        };
        {
          domain = "a";
          name = "append";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok (append_field event "x" (Json.Number "1")));
        };
        {
          domain = "a";
          name = "setnonobj";
          provider_id = None;
          run =
            (fun event ->
              incr hook_calls;
              Ok (set_field event "k" (Json.Bool true)));
        };
      ];
    tools =
      [
        {
          name = "ctx";
          description = "Ctx";
          input = None;
          run =
            (fun ~input:_ ~context ->
              incr tool_calls;
              Ok context);
        };
        {
          name = "const";
          description = "Const";
          input = None;
          run =
            (fun ~input:_ ~context:_ ->
              incr tool_calls;
              Ok (Json.Object [ ("c", Json.Number "3") ]));
        };
        {
          name = "emit";
          description = "Emit";
          input = None;
          run =
            (fun ~input ~context:_ ->
              incr tool_calls;
              emit_rpc_event ~rpc_id:"r9" ~name:"tooled" input;
              Ok input);
        };
      ];
    commands =
      [
        {
          name = "ok";
          description = None;
          run =
            (fun invocation ->
              incr command_calls;
              last_invocation := invocation;
              Ok ());
        };
        {
          name = "boom";
          description = None;
          run =
            (fun invocation ->
              incr command_calls;
              last_invocation := invocation;
              raise (Failure "cmd boom"));
        };
      ];
    rpcs = [ { id = "r9"; methods = [ "c" ] } ];
    transforms = (fun () -> !seed);
    artifact_providers =
      [
        {
          id = "aconst";
          name = "AC";
          capabilities = [];
          audiences = [];
          default_audience = "";
          prompt = "";
          has_read = false;
          run =
            (fun ~op:_ ~input:_ ->
              incr artifact_calls;
              Ok (Json.Array [ Json.Number "1" ]));
        };
        {
          id = "aecho";
          name = "AE";
          capabilities = [];
          audiences = [];
          default_audience = "";
          prompt = "";
          has_read = true;
          run =
            (fun ~op:_ ~input ->
              incr artifact_calls;
              Ok input);
        };
        {
          id = "arej";
          name = "AR";
          capabilities = [];
          audiences = [];
          default_audience = "";
          prompt = "";
          has_read = false;
          run =
            (fun ~op:_ ~input:_ ->
              incr artifact_calls;
              Error "art no");
        };
        {
          id = "aboom";
          name = "AB";
          capabilities = [];
          audiences = [];
          default_audience = "";
          prompt = "";
          has_read = false;
          run =
            (fun ~op:_ ~input:_ ->
              incr artifact_calls;
              raise (Invalid_argument "art bad"));
        };
      ];
    artifact_default = None;
    vcs_providers =
      [
        {
          id = "vconst";
          name = None;
          has_init = false;
          has_base = false;
          run =
            (fun ~op:_ ~input:_ ~abort_after_ms:_ ->
              incr callback_calls;
              Ok (Json.String "vc"));
        };
        {
          id = "vrej";
          name = None;
          has_init = false;
          has_base = false;
          run =
            (fun ~op:_ ~input:_ ~abort_after_ms:_ ->
              incr callback_calls;
              Error "vcs no");
        };
        {
          id = "vboom";
          name = None;
          has_init = false;
          has_base = false;
          run =
            (fun ~op:_ ~input:_ ~abort_after_ms:_ ->
              incr callback_calls;
              raise Not_found);
        };
      ];
    vcs_default = None;
    worktree_providers =
      [
        {
          id = "wconst";
          name = None;
          has_init = false;
          has_base = false;
          run =
            (fun ~op:_ ~input:_ ~abort_after_ms:_ ->
              incr callback_calls;
              Ok Json.Null);
        };
      ];
    worktree_default = None;
    on_load =
      (fun params ->
        incr load_calls;
        store_seed params;
        Ok ());
    on_rpc =
      (fun ~rpc_id:_ ~method_name _ ->
        incr rpc_calls;
        match method_name with
        | "c" -> Ok (Json.String "rv")
        | _ -> Error (rpc_error "rpc.internal" "RPC call failed"));
    on_event =
      (fun event ->
        incr event_calls;
        last_event := event;
        raise (Failure "event boom"));
    on_dispose =
      (fun () ->
        incr dispose_calls;
        raise (Failure "dispose boom"));
  }

let s8_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{\"state\":{\"agent\":{\"agents\":{\"a\":{\"id\":\"a\"}}}}}}";
    "{\"id\":2,\"method\":\"hook\",\"params\":{\"domain\":\"tool\",\"name\":\"execute.after\",\"event\":{\"tmp\":9,\"keep\":1}}}";
    "{\"id\":3,\"method\":\"hook\",\"params\":{\"domain\":\"a\",\"name\":\"ident\",\"event\":{\"z\":[1]}}}";
    "{\"id\":4,\"method\":\"hook\",\"params\":{\"domain\":\"a\",\"name\":\"append\",\"event\":{\"x\":0}}}";
    "{\"id\":5,\"method\":\"hook\",\"params\":{\"domain\":\"a\",\"name\":\"append\",\"event\":[1]}}";
    "{\"id\":6,\"method\":\"hook\",\"params\":{\"domain\":\"a\",\"name\":\"setnonobj\",\"event\":\"str\"}}";
    "{\"id\":7,\"method\":\"tool\",\"params\":{\"name\":\"ctx\",\"input\":{\"i\":1},\"context\":{\"c\":2}}}";
    "{\"id\":8,\"method\":\"tool\",\"params\":{\"name\":\"const\"}}";
    "{\"id\":9,\"method\":\"tool\",\"params\":{\"name\":\"emit\",\"input\":{\"d\":9}}}";
    "{\"id\":10,\"method\":\"command_execute\",\"params\":{\"name\":\"ok\",\"invocation\":{\"a\":1}}}";
    "{\"id\":11,\"method\":\"command_execute\",\"params\":{\"name\":\"boom\"}}";
    "{\"id\":12,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r9\",\"method\":\"c\"}}";
    "{\"id\":13,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"aconst\",\"op\":\"read\"}}";
    "{\"id\":14,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"aecho\",\"op\":\"create\",\"input\":{\"k\":\"v\"}}}";
    "{\"id\":15,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"arej\",\"op\":\"read\"}}";
    "{\"id\":16,\"method\":\"artifact_call\",\"params\":{\"providerID\":\"aboom\",\"op\":\"read\"}}";
    "{\"id\":17,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"vconst\",\"op\":\"info\"}}";
    "{\"id\":18,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"vrej\",\"op\":\"info\"}}";
    "{\"id\":19,\"method\":\"vcs_call\",\"params\":{\"providerID\":\"vboom\",\"op\":\"info\"}}";
    "{\"id\":20,\"method\":\"worktree_call\",\"params\":{\"providerID\":\"wconst\",\"op\":\"list\"}}";
    "{\"id\":21,\"method\":\"emit_event\",\"params\":{\"event\":{\"e\":1}}}";
    "{\"id\":22,\"method\":\"ping\"}";
    "{\"id\":23,\"method\":\"dispose\"}";
    "{\"id\":24,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r9\",\"method\":\"c\"}}";
    "{\"id\":25,\"method\":\"load\",\"params\":{\"state\":{\"model\":{\"models\":{}}}}}";
  ]

(* ---- S9 ---- *)

let s9_plugin : server_plugin =
  {
    (default_server ~id:"s9") with
    on_load =
      (fun params ->
        incr load_calls;
        emit_rpc_event ~rpc_id:"r9" ~name:"loaded" params;
        Ok ());
    transforms = (fun () -> Json.Object [ ("t", Json.Bool true) ]);
    rpcs = [ { id = "r9"; methods = [ "state" ] } ];
    on_rpc =
      (fun ~rpc_id:_ ~method_name _ ->
        incr rpc_calls;
        match method_name with
        | "state" -> Ok (state_json ())
        | _ -> Error (rpc_error "rpc.internal" "RPC call failed"));
    on_event =
      (fun event ->
        incr event_calls;
        last_event := event;
        ignore (call_host "evhost" Json.Null));
    on_dispose =
      (fun () ->
        incr dispose_calls;
        ignore (call_host "dhost" Json.Null));
  }

let s9_lines =
  [
    "{\"id\":1,\"method\":\"load\",\"params\":{\"path\":\"/p\"}}";
    "{\"id\":2,\"method\":\"emit_event\",\"params\":{\"event\":{\"e\":2}}}";
    "{\"reverse_id\":1,\"error\":\"ev denied\"}";
    "{\"id\":3,\"method\":\"rpc_call\",\"params\":{\"rpcID\":\"r9\",\"method\":\"state\"}}";
    "{\"id\":4,\"method\":\"dispose\"}";
    "{\"reverse_id\":2,\"result\":1}";
    "{\"id\":5,\"method\":\"ping\"}";
  ]

let () =
  match Sys.argv.(1) with
  | "units" -> units ()
  | "S1" -> run_server "S1" s1_plugin s1_lines
  | "S2" -> run_server "S2" (default_server ~id:"d1") s2_lines
  | "S3" -> run_server "S3" s3_plugin s3_lines
  | "S4a" -> run_server "S4a" s4a_plugin s4a_lines
  | "S4b" -> run_server "S4b" s4b_plugin s4b_lines
  | "S5a" -> run_server "S5a" s5a_plugin s5a_lines
  | "S5b" -> run_server "S5b" s5b_plugin s5b_lines
  | "S6" -> run_server "S6" s6_plugin s6_lines
  | "S7" -> run_server "S7" s7_plugin s7_lines
  | "S7b" -> run_server "S7b" (default_server ~id:"s7b") s7b_lines
  | "S7c" -> run_server "S7c" (default_server ~id:"s7c") s7c_lines
  | "S8" -> run_server "S8" s8_plugin s8_lines
  | "S9" -> run_server "S9" s9_plugin s9_lines
  | "T1" -> run_tui "T1" t1_plugin t1_lines
  | "T2" -> run_tui "T2" t2_plugin t2_lines
  | "T3" -> run_tui "T3" t3_plugin t3_lines
  | "T4" -> run_tui "T4" t4_plugin t4_lines
  | other ->
      pr ("unknown scenario " ^ other);
      exit 1
