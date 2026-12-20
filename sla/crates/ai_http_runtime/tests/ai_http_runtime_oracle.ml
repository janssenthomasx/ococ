(* Oracle: real lib/ai_http_runtime.ml + deps *)
open Ai_http_runtime
let b01 b = if b then "1" else "0"
let opt = function Some s -> s | None -> "-"
let fnum f =
  if Float.is_infinite f then (if f > 0. then "inf" else "-inf")
  else if Float.is_nan f then "nan"
  else if f = Float.floor f then Printf.sprintf "%.0f" f else Printf.sprintf "frac:%.0f" (f *. 1e9)
let fopt = function Some f -> fnum f | None -> "-"
let jopt = function Some j -> Json.to_string j | None -> "-"
let () =
  let durs = [ "30 seconds"; "1.5 hours"; "20 millis"; "Infinity";
    "-Infinity"; ""; "5"; "2 days 3 hours"; "-5 seconds"; "1.5.2 seconds";
    "10 parsecs"; "  45s  "; "100ms"; "2w"; "3 microseconds"; "7 ns" ] in
  List.iteri (fun i s ->
    Printf.printf "dur%d=%s\n" i (fopt (parse_duration_string s))) durs;
  let tos = [ None; Some (Json.Number "5000"); Some (Json.Bool false);
    Some (Json.String "30 seconds"); Some (Json.String "-5 seconds");
    Some (Json.Array [ Json.Number "2"; Json.Number "500000000" ]);
    Some (Json.Object [ ("seconds", Json.Number "30"); ("millis", Json.Number "5") ]);
    Some (Json.Object [ ("seconds", Json.Number "30"); ("milliseconds", Json.Number "5") ]);
    Some (Json.Object [ ("total", Json.Number "1000"); ("headers", Json.Bool false);
                        ("chunk", Json.String "2 seconds") ]);
    Some (Json.Object [ ("total", Json.Number "0") ]);
    Some (Json.Number "-1"); Some (Json.Bool true); Some (Json.String "junk");
    Some (Json.Object []) ] in
  List.iteri (fun i t ->
    Printf.printf "to%d=%s\n" i
      (match parse_timeouts t with
       | Some x -> Printf.sprintf "%s|%s|%s" (fnum x.total_ms)
                     (fnum x.headers_ms) (fnum x.chunk_ms)
       | None -> "-")) tos;
  List.iteri (fun i (v, fb) ->
    Printf.printf "dec%d=%s\n" i
      (match decode_timeout v ~fallback:fb with
       | Ok ms -> fnum ms | Error e -> e))
    [ (None, 123.); (Some (Json.Bool false), 1.); (Some (Json.String "junk"), 1.);
      (Some (Json.Number "-2"), 1.); (Some (Json.Object [("x", Json.Number "1")]), 1.) ];
  List.iteri (fun i ms -> Printf.printf "ttm%d=%d\n" i (to_timeout_ms ms))
    [ 0.; 0.1; 1.5; -5.; Float.infinity; 1e16 ];
  let t1 = { total_ms = 1000.; headers_ms = 5000.; chunk_ms = 2000. } in
  let t2 = { total_ms = Float.infinity; headers_ms = 300000.; chunk_ms = 900000. } in
  List.iteri (fun i t ->
    let tt = transport_timeouts t in
    let oi = function Some n -> string_of_int n | None -> "-" in
    Printf.printf "tt%d=%s|%s|%s\n" i (oi tt.Provider_transport.total_ms)
      (oi tt.headers_ms) (oi tt.chunk_ms)) [ t1; t2 ];
  List.iteri (fun i t ->
    let limit, scope = headers_limit t in
    Printf.printf "hl%d=%s|%s\n" i (fnum limit) scope) [ t1; t2 ];
  List.iteri (fun i (t, h, b) ->
    Printf.printf "ft%d=%s\n" i
      (match first_timeout t ~headers_after_ms:h ~body_stall_ms:b with
       | Some (op, scope, ms) -> Printf.sprintf "%s|%s|%d" op scope ms
       | None -> "-"))
    [ (t1, 2000., 0.); (t1, 100., 3000.); (t1, 900., 500.); (t1, 100., 100.);
      (t2, 100., 1000000.) ];
  List.iteri (fun i s ->
    Printf.printf "bt%d=%s%s\n" i (b01 (no_body_status s))
      (b01 (body_timeouts_apply t2 ~status:s))) [ 200; 204; 304; 101 ];
  let tr = timeout_reason ~url:"http://x" ~operation:"request" ~scope:"headers"
      ~timeout_ms:5000 () in
  Printf.printf "tr=%s|%s|%s|%s\n" tr.Provider_error.tag tr.message
    (opt tr.operation) (opt tr.route);
  let merges = [
    [ None; None ];
    [ Some (Json.Object [ ("http", Json.Object [ ("headers", Json.Object [("a", Json.String "1")]) ]) ]);
      Some (Json.Object [ ("http", Json.Object [ ("headers", Json.Object [("b", Json.String "2"); ("a", Json.String "3")]);
                                                  ("timeout", Json.Number "1000") ]) ]) ];
    [ Some (Json.Object [ ("http", Json.Object [ ("timeout", Json.Object [("headers", Json.Number "5")]);
                                                  ("body", Json.Object [("x", Json.Object [("p", Json.Number "1")])]);
                                                  ("encoding", Json.String "gzip") ]) ]);
      Some (Json.Object [ ("http", Json.Object [ ("timeout", Json.Number "2000");
                                                  ("body", Json.Object [("x", Json.Object [("q", Json.Number "2")]); ("y", Json.Number "3")]);
                                                  ("query", Json.Object [("k", Json.String "v")]) ]) ]) ];
    [ Some (Json.Object [ ("other", Json.Number "1") ]) ];
  ] in
  List.iteri (fun i items ->
    Printf.printf "merge%d=%s\n" i (jopt (merge_transport items))) merges;
  Printf.printf "methods=%d|%d|%d|%s%s\n" (List.length provider_call_methods)
    (List.length local_methods) (List.length effect_local_methods)
    (b01 (methods_complete (provider_call_methods @ local_methods) ~local:local_methods))
    (b01 (methods_complete provider_call_methods ~local:local_methods));
  Printf.printf "feb1=%s\n" (opt (frame_error_body ~reason_body:(Some "semantic")
    ~event_json:"{\"a\":1}" ~frame:"wire" ~execution_body:(Some "exec")));
  Printf.printf "feb2=%s\n" (opt (frame_error_body ~reason_body:(Some "{\"a\":1}")
    ~event_json:"{\"a\":1}" ~frame:"wire" ~execution_body:None));
  let http = Some { Provider_error.url = "u"; status = 500;
                    headers = [ ("x", "y") ] } in
  let isr = incomplete_stream_reason ~route:"chat" http in
  Printf.printf "isr=%s|%s|%s|%s\n" isr.tag isr.message (opt isr.problem)
    (match isr.http with Some h -> string_of_int h.status | None -> "-");
  let nrr = network_read_reason ~message:"reset" None in
  Printf.printf "nrr=%s|%s\n" nrr.tag (opt nrr.operation);
  let ier = invalid_event_reason ~route:"chat" ~frame:"{bad" in
  Printf.printf "ier=%s|%s|%s\n" ier.tag ier.message (opt ier.body);
  Printf.printf "hta1=%s\n" (match hosted_tool_arguments ~protocol:"anthropic"
      ~name:"search" "{\"q\":1}" with Ok j -> Json.to_string j | Error r -> r.tag);
  Printf.printf "hta2=%s\n" (match hosted_tool_arguments ~protocol:"anthropic"
      ~name:"search" "{bad" with Ok j -> Json.to_string j
      | Error r -> r.tag ^ "|" ^ r.message ^ "|" ^ opt r.body);
  let ce1 = client_error (Provider_error.make_reason "Network" "down") in
  Printf.printf "ce1=%s\n" (match ce1 with
    | Transport_error { description } -> "T|" ^ description
    | Status_code_error _ -> "S");
  let ce2 = client_error { (Provider_error.make_reason "Provider" "oops") with
      Provider_error.http; body = Some "errbody" } in
  Printf.printf "ce2=%s\n" (match ce2 with
    | Transport_error { description } -> "T|" ^ description
    | Status_code_error { status; body; _ } ->
        Printf.sprintf "S|%d|%s" status (opt body));
  let sse = [ (None, false, "message", "hello"); (None, false, "message", "");
    (None, false, "message", "null"); (None, false, "message", ": keepalive");
    (None, false, "message", "[DONE]"); (None, true, "message", "[DONE]");
    (Some [ "delta" ], false, "delta", "[DONE]");
    (Some [ "delta" ], false, "message", "hello") ] in
  List.iteri (fun i (events, include_done, event, data) ->
    Printf.printf "sse%d=%s\n" i
      (b01 (sse_data_kept ?events ~include_done ~event ~data ()))) sse;
  List.iteri (fun i l -> Printf.printf "line%d=%s\n" i (b01 (lines_kept l)))
    [ "x"; "  "; ""; "\t y" ];
  let trv = [ Json.Object [ ("type", Json.String "json"); ("value", Json.Number "1") ];
    Json.Object [ ("type", Json.String "text") ];
    Json.Object [ ("type", Json.String "content");
                  ("value", Json.Array [ Json.Object [ ("type", Json.String "text");
                                                       ("text", Json.String "hi") ] ]) ];
    Json.Object [ ("type", Json.String "content");
                  ("value", Json.Array [ Json.Object [ ("type", Json.String "file");
                                                       ("uri", Json.String "u") ] ]) ];
    Json.String "plain"; Json.Number "3" ] in
  List.iteri (fun i v ->
    Printf.printf "trv%d=%s|%s\n" i (b01 (is_tool_result_value v))
      (Json.to_string (tool_result_value_make v))) trv;
  Printf.printf "trvm=%s\n" (Json.to_string
    (tool_result_value_make ~type_:"content" (Json.String "x")));
  Printf.printf "proj1=%s\n" (Json.to_string (project ~to_model_output:None
    ~id:"1" ~input:Json.Null ~output:(Json.String "out")));
  Printf.printf "proj2=%s\n" (Json.to_string (project
    ~to_model_output:(Some (fun ~id:_ ~input:_ ~output:_ ->
      [ Json.Object [ ("type", Json.String "text"); ("text", Json.String "t") ] ]))
    ~id:"1" ~input:Json.Null ~output:Json.Null));
  Printf.printf "proj3=%s\n" (Json.to_string (project
    ~to_model_output:(Some (fun ~id:_ ~input:_ ~output:_ -> []))
    ~id:"1" ~input:Json.Null ~output:Json.Null));
  let echo = runtime_tool ~name:"echo" ~description:"echoes"
      ~input_schema:(Json.Object []) ~execute:(fun input _ -> input) () in
  let failer = runtime_tool ~name:"ns.fail" ~description:"fails"
      ~input_schema:(Json.Object [])
      ~execute:(fun _ _ -> raise (Tool_failure "boom")) () in
  let nohandler = runtime_tool ~name:"nohandler" ~description:"none"
      ~input_schema:(Json.Object []) () in
  let baddecode = runtime_tool ~name:"baddecode" ~description:"bd"
      ~input_schema:(Json.Object []) ~decode:(fun _ -> Error "nope")
      ~execute:(fun input _ -> input) () in
  let badencode = runtime_tool ~name:"badencode" ~description:"be"
      ~input_schema:(Json.Object []) ~encode:(fun _ -> Error "shape")
      ~execute:(fun input _ -> input) () in
  let tools = [ echo; failer; nohandler; baddecode; badencode ] in
  Printf.printf "defs=%s\n" (Json.to_string (Json.Array (to_definitions tools)));
  let calls = [ tool_call ~id:"1" ~name:"echo" (Json.String "hi");
    tool_call ~id:"2" ~name:"missing" Json.Null;
    tool_call ~id:"3" ~name:"fail" ~namespace:"ns" Json.Null;
    tool_call ~id:"4" ~name:"nohandler" Json.Null;
    tool_call ~id:"5" ~name:"baddecode" Json.Null;
    tool_call ~id:"6" ~name:"badencode" Json.Null ] in
  List.iteri (fun i call ->
    Printf.printf "disp%d=%s\n" i (match dispatch tools call with
      | Ok r -> Json.to_string r.result ^ "|" ^ Json.to_string (Json.Array r.events)
      | Error r -> "ERR|" ^ r.tag ^ "|" ^ r.message)) calls;
  Printf.printf "run=%s\n" (match run_tools tools
      [ (List.nth calls 0, None); (List.nth calls 1, Some "invalid args") ] with
    | Ok rs -> String.concat ";" (List.map (fun r -> Json.to_string r.result) rs)
    | Error r -> "ERR|" ^ r.tag)
