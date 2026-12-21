(* Scripted clock face: Rrlog clock stamp "YYYYMMDDHHMMSS"
   (UTC) drives Unix.time/gmtime for datetime_now. *)
type tm = {
  tm_sec : int;
  tm_min : int;
  tm_hour : int;
  tm_mday : int;
  tm_mon : int;
  tm_year : int;
}

let time () = 0.0

let gmtime _ =
  let stamp = Rrlog.now_stamp () in
  let part start len =
    Rrlog.int_of_string_default 0 (String.sub stamp start len)
  in
  {
    tm_year = part 0 4 - 1900;
    tm_mon = part 4 2 - 1;
    tm_mday = part 6 2;
    tm_hour = part 8 2;
    tm_min = part 10 2;
    tm_sec = part 12 2;
  }
