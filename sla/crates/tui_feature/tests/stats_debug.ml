(* Verbatim Stats_debug surface from lib/stats_debug.ml: activity, days_from_civil, civil_from_days, calendar, activity_calendar. *)
type activity = { date : string; steps : int }
let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = if y >= 0 then y else y - 399 in
  let era = era / 400 in
  let yoe = y - era * 400 in
  let mp = (m + 9) mod 12 in
  let doy = (153 * mp + 2) / 5 + d - 1 in
  let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy in
  era * 146097 + doe - 719468

let civil_from_days z =
  let z = z + 719468 in
  let era = if z >= 0 then z else z - 146096 in
  let era = era / 146097 in
  let doe = z - era * 146097 in
  let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365 in
  let y = yoe + era * 400 in
  let doy = doe - (365 * yoe + yoe / 4 - yoe / 100) in
  let mp = (5 * doy + 2) / 153 in
  let d = doy - (153 * mp + 2) / 5 + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  ((if m <= 2 then y + 1 else y), m, d)

type calendar = {
  weeks : int list list; (* per week, 7 levels Mon..Sun; -1 outside range *)
  months : (string * int) list; (* label, span in weeks *)
  clipped : bool;
}

let month_names =
  [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

let activity_calendar ~activity ~from_ms ~to_ms ~max_weeks =
  let ordinal_of_ms ms =
    let lt = Unix.localtime (ms /. 1000.) in
    days_from_civil (lt.Unix.tm_year + 1900) (lt.Unix.tm_mon + 1) lt.Unix.tm_mday
  in
  let from = ordinal_of_ms from_ms in
  let to_ = ordinal_of_ms (to_ms -. 1.) in
  (* getUTCDay of ordinal: 1970-01-01 was Thursday (4). *)
  let utc_day ordinal = ((ordinal + 4) mod 7 + 7) mod 7 in
  let monday = from - ((utc_day from + 6) mod 7) in
  let total = if to_ms <= from_ms then 0 else (to_ - monday) / 7 + 1 in
  let count = min total (min 53 (max 1 max_weeks)) in
  let start = monday + max 0 (total - count) * 7 in
  let values = List.map (fun a -> (a.date, a.steps)) activity in
  let levels =
    values |> List.map snd |> List.filter (fun s -> s > 0)
    |> List.sort_uniq compare
  in
  let level_of steps =
    if steps = 0 then 0
    else
      let rec index i = function
        | [] -> i
        | x :: _ when x = steps -> i
        | _ :: rest -> index (i + 1) rest
      in
      let idx = index 0 levels in
      max 1
        (int_of_float
           (ceil (float_of_int (idx + 1) /. float_of_int (List.length levels) *. 4.)))
  in
  let weeks =
    List.init count (fun week ->
        List.init 7 (fun day ->
            let date = start + week * 7 + day in
            if date < from || date > to_ then -1
            else
              let y, m, d = civil_from_days date in
              let key = Printf.sprintf "%04d-%02d-%02d" y m d in
              let steps = try List.assoc key values with Not_found -> 0 in
              level_of steps))
  in
  let month_label week =
    let ordinal = min to_ (max from (start + week * 7 + 3)) in
    let _, m, _ = civil_from_days ordinal in
    month_names.(m - 1)
  in
  let rec collect week prev acc =
    if week >= count then List.rev acc
    else
      let label = month_label week in
      if week = 0 || label <> prev then collect (week + 1) label ((week, label) :: acc)
      else collect (week + 1) prev acc
  in
  let starts = collect 0 "" [] in
  let months =
    List.mapi
      (fun i (week, label) ->
        let next =
          match List.nth_opt starts (i + 1) with Some (w, _) -> w | None -> count
        in
        (label, next - week))
      starts
  in
  { weeks; months; clipped = count < total }

(* ---------- stats: rendering (handlers/stats.ts renderStats) ---------- *)

