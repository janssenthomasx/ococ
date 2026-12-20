(* Scripted Unix face: clock queue (seconds, decimal), isatty
   flag, gmtime (real civil conversion), mkdir over the real
   fixture filesystem, kill logged. *)
type error = ENOENT | EEXIST | ENOTDIR | EPERM | ENOTTY | EINVAL
exception Unix_error of error * string * string
type file_descr = int
let stdin = 0
let stdout = 1
let stderr = 2
let clock = ref 1000.0
let gettimeofday () =
  match Twlog.pop "clock" with
  | Some s -> clock := float_of_string s; !clock
  | None -> clock := !clock +. 0.001; !clock
let set_clock v = clock := v
let isatty _fd = Twlog.get_flag "isatty"
let kill pid sig_ =
  Twlog.logf "unix.kill pid=%d sig=%d" pid sig_;
  if Twlog.get_flag "kill_error" then raise (Unix_error (EPERM, "kill", ""))
type tm = { tm_sec:int; tm_min:int; tm_hour:int; tm_mday:int; tm_mon:int;
            tm_year:int; tm_wday:int; tm_yday:int; tm_isdst:bool }
let gmtime t =
  (* civil-from-days (Howard Hinnant), floor division *)
  let days = int_of_float (Float.floor (t /. 86400.)) in
  let secs = int_of_float (t -. float_of_int days *. 86400.) in
  let z = days + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - era * 146097 in
  let yoe = (doe - doe/1460 + doe/36524 - doe/146096) / 365 in
  let y = yoe + era * 400 in
  let doy = doe - (365*yoe + yoe/4 - yoe/100) in
  let mp = (5*doy + 2)/153 in
  let d = doy - (153*mp+2)/5 + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = if m <= 2 then y + 1 else y in
  { tm_sec = secs mod 60; tm_min = (secs/60) mod 60; tm_hour = secs/3600;
    tm_mday = d; tm_mon = m - 1; tm_year = y - 1900;
    tm_wday = 0; tm_yday = 0; tm_isdst = false }
let mkdir path perm =
  Twlog.logf "unix.mkdir path=%s perm=%o" (Twlog.esc path) perm;
  if Sys.file_exists path then raise (Unix_error (EEXIST, "mkdir", path));
  let rc = Sys.command ("mkdir " ^ Filename.quote path) in
  if rc <> 0 then raise (Unix_error (ENOENT, "mkdir", path))
external putenv : string -> string -> unit = "unix_putenv"
external chdir : string -> unit = "unix_chdir"
