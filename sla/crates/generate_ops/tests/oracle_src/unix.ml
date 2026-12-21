(* Scripted Unix face: sleep logs instead of sleeping, the
   wall clock is a scripted float, gmtime is the civil-date
   conversion (same algorithm the SLA port implements). *)
type tm = {
  tm_sec : int; tm_min : int; tm_hour : int; tm_mday : int;
  tm_mon : int; tm_year : int; tm_wday : int; tm_yday : int;
  tm_isdst : bool;
}
let clock = ref 1000.0
let gettimeofday () = !clock
let sleepf seconds =
  Host_log.add
    (Printf.sprintf "sleep ms=%d" (int_of_float (Float.round (seconds *. 1000.))))
let gmtime seconds =
  let total = int_of_float (Float.floor seconds) in
  let days = if total >= 0 then total / 86400 else - ((-total + 86399) / 86400) in
  let rem = total - (days * 86400) in
  (* Howard Hinnant civil_from_days, epoch 1970-01-01. *)
  let z = days + 719468 in
  let era = if z >= 0 then z / 146097 else (z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let y = yoe + (era * 400) in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let year = if m <= 2 then y + 1 else y in
  {
    tm_sec = rem mod 60;
    tm_min = (rem / 60) mod 60;
    tm_hour = rem / 3600;
    tm_mday = d;
    tm_mon = m - 1;
    tm_year = year - 1900;
    tm_wday = 0;
    tm_yday = 0;
    tm_isdst = false;
  }
