open Generation

let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let print_error (e : error) =
  Printf.printf "%s|%s|%s|%s|%s|%b\n" e.tag e.message
    (match e.problem with Some p -> p | None -> "-")
    (match e.scope with Some s -> s | None -> "-")
    (match e.timeout_ms with Some t -> string_of_int t | None -> "-")
    e.retryable

let duration_cases =
  [
    "5000"; "5 s"; "5s"; " 5 s "; "1.5 minutes"; "3 nanos"; "3 nano"; "3 ns";
    "3 micros"; "3 micro"; "3 us"; "3 millis"; "3 milli"; "3 ms"; "3 seconds";
    "3 second"; "3 s"; "3 minutes"; "3 minute"; "3 m"; "3 hours"; "3 hour";
    "3 h"; "3 days"; "3 day"; "3 d"; "3 weeks"; "3 week"; "3 w"; "100 ns";
    "100 us"; "100 ms"; "abc"; "5 x"; "5 s extra"; ""; "1e3"; "-5 s"; "inf";
    "nan"; "0x10"; "0x1p4"; "0x1.8p1"; "1_000"; "+5"; ".5"; "5."; "5e-3";
    "Infinity"; "INF"; "-inf"; "1e400"; "1e-400"; "5\ts"; "2.5e-324";
    "4.9e-324"; "0.1"; "3.141592653589793238462643383279"; "1e22"; "1e23";
    "123456789.123456789"; "0x1.fffffffffffffp1023"; "0x1p-1074";
    "0x1p-1075"; "0x1.8p-1074"; "5e-324"; "2.4703282292062327e-324";
    "1.7976931348623157e308"; "1.7976931348623159e308"; "0.30000000000000004";
    "9007199254740993"; "0.5 s"; "1_0 ms"; "  7   minutes  "; "7\tminutes";
    "5 s "; "5  s"; "-0"; "-0.0 s"; "0x.8"; "1.e3"; "1e_3"; "inf s"; "nan s";
  ]

let format_cases =
  [
    0.0; 0.5; 0.0004; 0.9999; 1.0; 1.5; 999.0; 1000.0; 1500.0; 59999.0;
    60000.0; 90000.0; 3600000.0; 86400000.0; 604800000.0; 1234.5678;
    1000.0004; 0.0000625; -5.0; 0.0000015; 0.0000025; 86399999.0; 3599999.0;
    59999.9999; 1000.0005; 1000.0015; 1000.0025; 2500.0; 0.125; 0.375;
  ]

let polling_cases =
  [
    (None, None); (Some "2 s", None); (None, Some "1 m");
    (Some "bogus", None); (None, Some "5 x"); (Some "bogus", Some "5 x");
    (Some "0", None); (Some "  3   s  ", Some "90 s");
  ]

let obs_cases : (string * running) list =
  let r0 = (running ()) in
  [
    ("gen1", r0);
    ( "gen2",
      {
        r0 with
        progress = Some 0.5;
        window = Some 3.0;
        total_windows = Some 12.0;
        rendered_seconds = Some 30.25;
        eta_seconds = Some 45.0;
        queue_position = Some 1.0;
        queue_wait_seconds = Some 2.0;
        phase = Some "refine";
        step = Some 7.0;
        total_steps = Some 20.0;
        refine_step = Some 2.0;
        refine_total = Some 4.0;
        preview_urls = Some [ "https://x/1.png"; "https://x/2.png" ];
      } );
    ("gen3", { r0 with progress = Some 1e20 });
    ("gen4", { r0 with progress = Some 1234567.0 });
    ("gen5", { r0 with progress = Some 0.0000123 });
    ("gen6", { r0 with progress = Some 100000.0 });
    ("gen7", { r0 with progress = Some 999999.5 });
    ("gen8", { r0 with progress = Some 0.0001 });
    ("gen9", { r0 with progress = Some 0.00001 });
    ("gen10", { r0 with progress = Some 2.675 });
    ("gen11", { r0 with progress = Some (-0.0) });
    ("gen12", { r0 with progress = Some 123456.0 });
    ("gen13", { r0 with progress = Some 0.30000000000000004 });
    ("gen14", { r0 with progress = Some infinity });
    ("gen15", { r0 with progress = Some nan });
    ("gen16", { r0 with progress = Some 0.000123456 });
    ("gen17", { r0 with progress = Some 99999.95 });
    ("gen18", { r0 with progress = Some (-12.5) });
    ("gen19", { r0 with progress = Some 1.005 });
    ("gen20", { r0 with progress = Some 123456789.0 });
    ("gen21", { r0 with preview_urls = Some [] });
    ("gen22", { r0 with phase = Some ""; preview_urls = Some [ "u" ] });
  ]

type outcome = SHang | ReadyS of status
type routcome = RHang | ROk of string | RErr of error
type coutcome = CHang | COk | CErr of error

let full_running =
  {
    progress = Some 0.25;
    window = Some 2.0;
    total_windows = Some 8.0;
    rendered_seconds = Some 10.0;
    eta_seconds = Some 30.0;
    queue_position = Some 0.0;
    queue_wait_seconds = Some 0.0;
    phase = Some "render";
    step = Some 5.0;
    total_steps = Some 20.0;
    refine_step = Some 1.0;
    refine_total = Some 3.0;
    preview_urls = Some [ "https://p/a.png" ];
  }

let err1 =
  make_error ~tag:"UpstreamError" ~message:"boom" ~scope:"status"
    ~retryable:true ()

let run_case name ~poll ~interrupt ~take ~expand ~id ~initial ~seq ~result
    ~cancel =
  let status_calls = ref 0 in
  let result_calls = ref 0 in
  let cancel_calls = ref 0 in
  let idx = ref 0 in
  let route : string route =
    {
      status =
        (fun () ->
          incr status_calls;
          let o = List.nth seq (min !idx (List.length seq - 1)) in
          incr idx;
          match o with SHang -> Hang | ReadyS s -> Ready s);
      result =
        (fun () ->
          incr result_calls;
          match result with
          | RHang -> Hang
          | ROk v -> Ready (Ok v)
          | RErr e -> Ready (Error e));
      cancel =
        (match cancel with
        | None -> None
        | Some c ->
            Some
              (fun () ->
                incr cancel_calls;
                match c with
                | CHang -> Hang
                | COk -> Ready (Ok ())
                | CErr e -> Ready (Error e)));
    }
  in
  let started : string started = { id; status = initial; route } in
  let expand_fn = match expand with 0 -> (fun v -> v) | _ -> fun v -> "X:" ^ v in
  let events, outcome =
    result_events ~poll ?interrupt_at_ms:interrupt ?take started expand_fn
  in
  Printf.printf "case %s\n" name;
  (match outcome with
  | Done v -> Printf.printf "done %s\n" v
  | Failed_with e ->
      Printf.printf "failed ";
      print_error e
  | Interrupted -> Printf.printf "interrupted\n");
  Printf.printf "calls %d %d %d\n" !status_calls !result_calls !cancel_calls;
  List.iter
    (fun o -> Printf.printf "obs %s\n" (Json.to_string (observation_json o)))
    events

let () =
  List.iter
    (fun s ->
      match duration_of_string s with
      | Some f -> Printf.printf "dur %s\n" (bits f)
      | None -> Printf.printf "dur none\n")
    duration_cases;
  List.iter
    (fun f -> Printf.printf "fmt %s\n" (format_duration f))
    format_cases;
  List.iter
    (fun (i, t) ->
      match polling ?interval:i ?timeout:t () with
      | Ok p -> Printf.printf "poll %s %s\n" (bits p.interval_ms) (bits p.timeout_ms)
      | Error e ->
          Printf.printf "pollerr ";
          print_error e)
    polling_cases;
  List.iter
    (fun (id, t) ->
      Printf.printf "timeout ";
      print_error (timeout_error id t))
    [ ("g1", 600000.0); ("g2", 1500.2); ("g3", 0.0); ("g4", -5.0); ("g5", 0.4) ];
  List.iter
    (fun (id, r) ->
      Printf.printf "obsjson %s\n"
        (Json.to_string (observation_json (observation id r))))
    obs_cases;
  let p1000 = { interval_ms = 1000.0; timeout_ms = 10000.0 } in
  let p2500 = { interval_ms = 1000.0; timeout_ms = 2500.0 } in
  let run name ?(poll = p1000) ?interrupt ?take ?(expand = 0) ?(id = "g") ~initial ~seq ~result ~cancel () =
    run_case name ~poll ~interrupt ~take ~expand ~id ~initial ~seq ~result ~cancel
  in
  run "w1" ~initial:Completed ~seq:[ ReadyS Completed ] ~result:(ROk "v1") ~cancel:None ();
  run "w2" ~initial:(Failed err1) ~seq:[ ReadyS Completed ] ~result:(RErr err1) ~cancel:None ();
  run "w3" ~initial:Cancelled ~seq:[ ReadyS Completed ] ~result:(ROk "v3") ~cancel:None ();
  run "w4" ~initial:Expired ~seq:[ ReadyS Completed ] ~result:(ROk "v4") ~cancel:None ();
  run "w5" ~initial:Completed ~seq:[ ReadyS Completed ] ~result:RHang ~cancel:None ();
  run "w6" ~initial:Completed ~seq:[ ReadyS Completed ] ~result:RHang ~cancel:(Some COk) ~interrupt:500.0 ();
  run "w7" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v7") ~cancel:None ();
  run "w8" ~poll:p2500 ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())) ] ~result:(ROk "v8") ~cancel:None ();
  run "w9" ~initial:(Running (running ())) ~seq:[ SHang ] ~result:(ROk "v9") ~cancel:(Some COk) ~interrupt:1500.0 ();
  run "w10" ~initial:(Running (running ())) ~seq:[ SHang ] ~result:(ROk "v10") ~cancel:(Some CHang) ~interrupt:1500.0 ();
  run "w11" ~poll:({ interval_ms = 20000.0; timeout_ms = 10000.0 }) ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())) ] ~result:(ROk "v11") ~cancel:None ();
  run "w12" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v12") ~cancel:(Some COk) ~interrupt:500.0 ();
  run "w13" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v13") ~cancel:(Some COk) ~interrupt:1000.0 ();
  run "w14" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v14") ~cancel:(Some COk) ~interrupt:0.0 ();
  run "w15" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())) ] ~result:(ROk "v15") ~cancel:(Some COk) ~take:2 ();
  run "w16" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())) ] ~result:(ROk "v16") ~cancel:(Some COk) ~take:0 ();
  run "w17" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v17") ~cancel:(Some COk) ~take:10 ();
  run "w18" ~initial:Completed ~seq:[ ReadyS Completed ] ~result:(ROk "v18") ~cancel:None ~expand:1 ();
  run "w19" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS (Failed err1) ] ~result:(RErr err1) ~cancel:None ();
  run "w20" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())) ] ~result:(ROk "v20") ~cancel:None ~take:1 ();
  run "w21" ~initial:(Running (running ())) ~seq:[ ReadyS Completed ] ~result:RHang ~cancel:(Some COk) ~interrupt:500.0 ();
  run "w22" ~poll:({ interval_ms = 1000.0; timeout_ms = 0.0 }) ~initial:(Running (running ())) ~seq:[ ReadyS Completed ] ~result:(ROk "v22") ~cancel:None ();
  run "w23" ~poll:({ interval_ms = 0.0; timeout_ms = 10000.0 }) ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v23") ~cancel:None ();
  run "w24" ~poll:({ interval_ms = -500.0; timeout_ms = 10000.0 }) ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); ReadyS Completed ] ~result:(ROk "v24") ~cancel:None ();
  run "w25" ~poll:p2500 ~initial:(Running (running ())) ~seq:[ ReadyS (Running full_running) ] ~result:(ROk "v25") ~cancel:None ();
  run "w26" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())) ] ~result:(ROk "v26") ~cancel:(Some (CErr err1)) ~take:1 ();
  run "w27" ~initial:(Running (running ())) ~seq:[ ReadyS (Running (running ())); SHang ] ~result:(ROk "v27") ~cancel:(Some COk) ~interrupt:1500.0 ();
  run "w28" ~initial:(Running (running ())) ~seq:[ ReadyS Cancelled ] ~result:(ROk "v28") ~cancel:None ();
  (* wait() path: observations discarded but drive identical *)
  let status_calls = ref 0 in
  let route : string route =
    {
      status =
        (fun () ->
          incr status_calls;
          if !status_calls <= 2 then Ready (Running (running ()))
          else Ready Completed);
      result = (fun () -> Ready (Ok "vw"));
      cancel = None;
    }
  in
  let started : string started =
    { id = "gw"; status = Running (running ()); route }
  in
  (match wait ~poll:p1000 started with
  | Done v -> Printf.printf "wait done %s calls %d\n" v !status_calls
  | Failed_with e ->
      Printf.printf "wait failed ";
      print_error e
  | Interrupted -> Printf.printf "wait interrupted\n")
