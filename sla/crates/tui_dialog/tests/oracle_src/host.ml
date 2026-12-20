(* Scripted host for the tui_dialog oracle: clock and timezone
   offset injected by the oracle driver; every call logged.
   localtime is Unix.gmtime shifted by the scripted fixed
   offset (the SLA port computes the same civil time from
   days); gettimeofday / now_ms return scripted values. *)
let now_ms_value = ref 0L
let now_sec_value = ref 0.0
let tz_offset_sec = ref 0
let log = ref []

let reset ~now_ms ~now_sec ~tz_offset =
  now_ms_value := now_ms;
  now_sec_value := now_sec;
  tz_offset_sec := tz_offset;
  log := []

let note entry = log := entry :: !log
let entries () = List.rev !log

let now_ms () =
  note "now_ms";
  !now_ms_value

let gettimeofday () =
  note "gettimeofday";
  !now_sec_value

let localtime sec =
  note "localtime";
  Unix.gmtime (sec +. float_of_int !tz_offset_sec)
