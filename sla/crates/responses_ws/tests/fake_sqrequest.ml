(* Fake sqrequest --ws host for the responses_ws oracle.
   Speaks the host line protocol: reads the init line, prints
   {"ready":true} (or an error line for a CONNECTFAIL script),
   then for each message line emits scripted host lines until
   a "W" directive (wait for the next message) or EOF.
   Directives: "W", "SLEEP <ms>", "PRE" (only as the first
   directive: emit the following lines up to "W" right after
   ready, before any message, so the exchange reader finds
   them already queued and no idle clock races delivery),
   anything else is sent raw.
   Script/state/received paths come from FAKE_SCRIPT /
   FAKE_STATE / FAKE_RECEIVED; the state file carries the
   script index across respawns (rotation scenarios), and
   every received line is appended to FAKE_RECEIVED. *)

let read_lines path =
  let ic = open_in path in
  let rec go acc =
    match input_line ic with
    | line -> go (line :: acc)
    | exception End_of_file ->
        close_in ic;
        List.rev acc
  in
  go []

let read_state path =
  match open_in path with
  | ic ->
      let value =
        match input_line ic with
        | line -> int_of_string_opt (String.trim line)
        | exception End_of_file -> None
      in
      close_in ic;
      Option.value value ~default:0
  | exception Sys_error _ -> 0

let write_state path index =
  let oc = open_out path in
  Printf.fprintf oc "%d\n" index;
  close_out oc

let append_received path line =
  let oc = open_out_gen [ Open_append; Open_creat ] 0o644 path in
  output_string oc (line ^ "\n");
  close_out oc

let emit line =
  print_string (line ^ "\n");
  flush stdout

let () =
  let script_path = Sys.getenv "FAKE_SCRIPT" in
  let state_path = Sys.getenv "FAKE_STATE" in
  let received_path = Sys.getenv "FAKE_RECEIVED" in
  let script = Array.of_list (read_lines script_path) in
  let index = ref (read_state state_path) in
  let save () = write_state state_path !index in
  (match input_line stdin with
   | init -> append_received received_path init
   | exception End_of_file -> exit 0);
  if !index < Array.length script && script.(!index) = "CONNECTFAIL" then begin
    incr index;
    save ();
    emit "{\"error\":\"connect refused\"}";
    exit 0
  end;
  emit "{\"ready\":true}";
  if !index < Array.length script && script.(!index) = "PRE" then begin
    incr index;
    let rec pre () =
      if !index < Array.length script then begin
        let directive = script.(!index) in
        incr index;
        save ();
        if directive <> "W" then begin
          emit directive;
          pre ()
        end
      end
    in
    save ();
    pre ()
  end;
  let rec loop () =
    match input_line stdin with
    | line ->
        append_received received_path line;
        if line = "{\"close\":true}" then exit 0;
        let rec send () =
          if !index < Array.length script then begin
            let directive = script.(!index) in
            incr index;
            save ();
            if directive = "W" then ()
            else if
              String.length directive > 6
              && String.sub directive 0 6 = "SLEEP "
            then begin
              let ms =
                int_of_string (String.sub directive 6 (String.length directive - 6))
              in
              Unix.sleepf (float_of_int ms /. 1000.);
              send ()
            end
            else begin
              emit directive;
              send ()
            end
          end
        in
        send ();
        loop ()
    | exception End_of_file -> ()
  in
  loop ()
