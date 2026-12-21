let format_reset_time ms =
  let tm = Unix.localtime (ms /. 1000.) in
  let hour = tm.Unix.tm_hour in
  let suffix = if hour < 12 then "AM" else "PM" in
  let hour12 = match hour mod 12 with 0 -> 12 | h -> h in
  Printf.sprintf "%d:%02d %s" hour12 tm.Unix.tm_min suffix
