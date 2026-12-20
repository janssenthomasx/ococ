(* Oracle for logging: lib/logging.ml over lib/global_paths.ml.
   Trim scenarios run on $FIXDIR/trim_ocaml/*; the runner
   compares resulting bytes against the SLA twin tree. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bool_s b = if b then "true" else "false"
let fixdir = Sys.getenv "FIXDIR"
let in_fix name = Filename.concat fixdir name

let write_file path contents =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc

let read_file path =
  let ic = open_in_bin path in
  let contents = really_input_string ic (in_channel_length ic) in
  close_in ic;
  contents

let () =
  let file_case local channel tag =
    (* Runner sets HOME=$FIXDIR/home, so Global_paths.current
       resolves the same log dir the SLA side computes. *)
    Printf.printf "file[%s]=%s\n" tag
      (esc (Logging.file ~local ~channel ()))
  in
  file_case true "local" "local";
  file_case false "local" "nonlocal";
  file_case true "dev build/1" "sanitize";
  file_case true "" "empty-channel";
  file_case true "a.b_c-d" "kept-chars";
  file_case true "caf\xc3\xa9" "utf8";
  file_case false "whatever" "nonlocal-channel";
  List.iter
    (fun level ->
      Printf.printf "level=%s\n" (Logging.level_name level))
    [ Logging.Debug; Logging.Info; Logging.Warn; Logging.Error ];
  Printf.printf "capacity=%d max=%d keep=%d interval=%.1f\n" Logging.capacity
    Logging.log_max_bytes Logging.log_keep_bytes
    Logging.log_trim_interval_seconds;
  let due_case last now tag =
    Printf.printf "due[%s]=%s\n" tag (bool_s (Logging.trim_due ~last ~now))
  in
  due_case 0. 3599. "before";
  due_case 0. 3600. "exact";
  due_case 100. 3700. "after";
  due_case 100. 50. "backwards";
  (* Ring buffer: drive the real module. Sink captures lines. *)
  let captured = ref [] in
  Logging.set_sink (Some (fun line -> captured := !captured @ [ line ]));
  Logging.debug "first";
  Logging.info "multi\n\nline\n";
  Logging.warn "";
  Logging.error "\n\n";
  Printf.printf "recent1=%s\n"
    (String.concat ";" (List.map esc (Logging.recent ())));
  Printf.printf "captured1=%s\n"
    (String.concat ";" (List.map esc !captured));
  for i = 1 to 205 do
    Logging.info (Printf.sprintf "bulk-%d" i)
  done;
  let recent = Logging.recent () in
  Printf.printf "recent2_len=%d first=%s last=%s\n" (List.length recent)
    (esc (List.hd recent))
    (esc (List.nth recent (List.length recent - 1)));
  Logging.set_sink None;
  Logging.info "to-stderr";
  Printf.printf "recent3_last=%s captured_len=%d\n"
    (esc (List.nth (Logging.recent ()) (List.length (Logging.recent ()) - 1)))
    (List.length !captured);
  (* Trim scenarios on twin files. *)
  let root = in_fix "trim_ocaml" in
  let lines n =
    String.concat "" (List.init n (fun i -> Printf.sprintf "line-%04d\n" i))
  in
  let scenario name contents ~max ~keep setup =
    let target = Filename.concat root name in
    write_file target contents;
    setup target;
    let status =
      try
        Logging.trim ~max ~keep target;
        "ran"
      with Unix.Unix_error _ -> "raised"
    in
    let lock_exists = Sys.file_exists (target ^ ".trim") in
    Printf.printf "trim[%s]=%s lock=%s size=%d\n" name status
      (bool_s lock_exists)
      (try String.length (read_file target) with Sys_error _ -> 0)
  in
  let noop _ = () in
  scenario "small.log" (lines 5) ~max:1000 ~keep:100 noop;
  scenario "big.log" (lines 100) ~max:100 ~keep:50 noop;
  scenario "exact.log" (lines 10) ~max:100 ~keep:100 noop;
  scenario "nonewline.log" (String.make 200 'x') ~max:100 ~keep:50 noop;
  scenario "tailnl.log" (String.make 150 'x' ^ "\nend") ~max:100 ~keep:50 noop;
  scenario "keep0.log" (lines 20) ~max:10 ~keep:0 noop;
  scenario "missing.log" "" ~max:10 ~keep:5 (fun target ->
      Sys.remove target);
  scenario "locked.log" (lines 100) ~max:100 ~keep:50 (fun target ->
      Unix.mkdir (target ^ ".trim") 0o755);
  scenario "stale.log" (lines 100) ~max:100 ~keep:50 (fun target ->
      let lock = target ^ ".trim" in
      Unix.mkdir lock 0o755;
      let old = Unix.gettimeofday () -. 1000. in
      Unix.utimes lock old old);
  scenario "bigchunk.log"
    (String.concat "" (List.init 9000 (fun i -> Printf.sprintf "row-%05d-abcdefghij\n" i)))
    ~max:1000 ~keep:70000 noop
