(* stats / debug / upgrade / uninstall command logic, aligned with
   opencode packages/cli/src/commands/handlers/{stats,upgrade,uninstall}.ts,
   handlers/debug/*.ts, services/updater.ts (+ updater-action.ts),
   schema/src/session-stats.ts and util/src/activity-calendar.ts.

   Pure logic only: server requests, process execution, prompts and the
   clack spinner/intro rendering stay with the caller (cli wiring). *)

(* ---------- small string helpers (JS string semantics approximated) ------ *)

let trim s =
  let n = String.length s in
  let i = ref 0 and j = ref (n - 1) in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n' || s.[!i] = '\r') do
    incr i
  done;
  while !j >= !i && (s.[!j] = ' ' || s.[!j] = '\t' || s.[!j] = '\n' || s.[!j] = '\r') do
    decr j
  done;
  if !j < !i then "" else String.sub s !i (!j - !i + 1)

let trim_end s =
  let j = ref (String.length s - 1) in
  while !j >= 0 && (s.[!j] = ' ' || s.[!j] = '\t' || s.[!j] = '\r') do
    decr j
  done;
  String.sub s 0 (!j + 1)

let starts_with s prefix =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let ends_with s suffix =
  let n = String.length suffix and m = String.length s in
  m >= n && String.sub s (m - n) n = suffix

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  if m = 0 then true
  else
    let rec go i =
      if i + m > n then false
      else if String.sub s i m = sub then true
      else go (i + 1)
    in
    go 0

let lowercase = String.lowercase_ascii

let contains_ci s sub = contains_sub (lowercase s) (lowercase sub)

(* UTF-8 codepoint length/slice: JS counts UTF-16 units, equal for BMP text
   outside surrogate pairs. *)
let utf8_len s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then acc
    else
      let c = Char.code s.[i] in
      let step =
        if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4
      in
      go (i + step) (acc + 1)
  in
  go 0 0

let utf8_slice s count =
  let n = String.length s in
  let rec go i k =
    if i >= n || k = 0 then i
    else
      let c = Char.code s.[i] in
      let step =
        if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4
      in
      go (min n (i + step)) (k - 1)
  in
  String.sub s 0 (go 0 count)

let pad_end s width =
  let len = utf8_len s in
  if len >= width then s else s ^ String.make (width - len) ' '

let pad_start s width =
  let len = utf8_len s in
  if len >= width then s else String.make (width - len) ' ' ^ s

let split_lines s = String.split_on_char '\n' s

let replace_all from repl s =
  if from = "" then s
  else
    let buf = Buffer.create (String.length s) in
    let n = String.length s and m = String.length from in
    let rec go i =
      if i >= n then ()
      else if i + m <= n && String.sub s i m = from then (
        Buffer.add_string buf repl;
        go (i + m))
      else (
        Buffer.add_char buf s.[i];
        go (i + 1))
    in
    go 0;
    Buffer.contents buf

(* ---------- stats: types (schema/session-stats.ts) ---------- *)

type tokens = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}

let zero_tokens =
  { input = 0.; output = 0.; reasoning = 0.; cache_read = 0.; cache_write = 0. }

(* TokenUsage.total *)
let total_tokens t = t.input +. t.output +. t.reasoning +. t.cache_read +. t.cache_write

type model_usage = {
  provider_id : string;
  model_id : string;
  variant : string option;
  steps : int;
  tokens : tokens;
  cost : float;
}

type tool_usage = {
  name : string;
  calls : int;
  succeeded : int;
  failed : int;
  unfinished : int;
  duration_p50 : float option;
}

type tool_totals = {
  t_calls : int;
  t_succeeded : int;
  t_failed : int;
  t_unfinished : int;
}

type tools =
  | Tools_none
  | Tools_summary of tool_totals
  | Tools_detail of tool_totals * tool_usage list

type activity = { date : string; steps : int }

type stats = {
  range_from_ms : float;
  range_to_ms : float;
  sessions : int;
  subagents : int;
  prompts : int;
  steps : int;
  tokens : tokens;
  cost : float;
  tools : tools;
  active_days : int;
  streak : int;
  activity : activity list;
  models : model_usage list;
}

(* ---------- stats: options / range ---------- *)

type stats_options = {
  days : int option;
  year : int option;
  all : bool;
  project : string option;
  models : bool;
  tools : bool;
  cost : bool;
  full : bool;
  limit : int;
  json : bool;
}

let default_stats_options =
  {
    days = None;
    year = None;
    all = false;
    project = None;
    models = false;
    tools = false;
    cost = false;
    full = false;
    limit = 5;
    json = false;
  }

(* Command spec validation (commands.ts stats params) plus the handler's
   combination check. Empty --project is treated as absent (handler
   [input.project || undefined]). *)
let validate_stats_options o =
  let project = match o.project with Some "" -> None | p -> p in
  let o = { o with project } in
  match o.days with
  | Some d when d < 0 ->
      Error
        (Printf.sprintf
           "Invalid value for flag --days: \"%d\". Expected: Schema \
            validation failed: Expected a value greater than or equal to 0"
           d)
  | _ -> (
      match o.year with
      | Some y when y < 1970 || y > 9999 ->
          Error
            (Printf.sprintf
               "Invalid value for flag --year: \"%d\". Expected: Schema \
                validation failed: Expected a value between 1970 and 9999"
               y)
      | _ ->
          if o.limit < 1 then
            Error
              (Printf.sprintf
                 "Invalid value for flag --limit: \"%d\". Expected: Schema \
                  validation failed: Expected a value greater than or equal \
                  to 1"
                 o.limit)
          else
            let chosen =
              (if o.days <> None then 1 else 0)
              + (if o.year <> None then 1 else 0)
              + if o.all then 1 else 0
            in
            if chosen > 1 then Error "--days, --year, and --all cannot be combined"
            else Ok o)

type tool_mode = Mode_none | Mode_summary | Mode_detail

let tool_mode_name = function
  | Mode_none -> "none"
  | Mode_summary -> "summary"
  | Mode_detail -> "detail"

(* Handler: tools = json||tools||full ? "detail" : details ? "none" : "summary"
   where details = models||tools||cost||full. *)
let requested_tool_mode o =
  if o.json || o.tools || o.full then Mode_detail
  else if o.models || o.cost then Mode_none
  else Mode_summary

let stats_scope project =
  match project with
  | None -> "all projects"
  | Some "." -> "current project"
  | Some _ -> "selected project"

(* Civil date <-> ordinal (Howard Hinnant's algorithms), ordinal 0 = 1970-01-01
   to match activity-calendar's Date.UTC(...)/86_400_000. *)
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

let local_midnight_ms y m d =
  (* JS new Date(y, m-1, d) in local time. mktime + wall-clock correction
     handles DST offsets. *)
  let tm =
    {
      Unix.tm_sec = 0;
      tm_min = 0;
      tm_hour = 0;
      tm_mday = d;
      tm_mon = m - 1;
      tm_year = y - 1900;
      tm_wday = 0;
      tm_yday = 0;
      tm_isdst = false;
    }
  in
  let t, _ = Unix.mktime tm in
  let rec fix t tries =
    let lt = Unix.localtime t in
    let want = days_from_civil y m d in
    let have =
      days_from_civil (lt.Unix.tm_year + 1900) (lt.Unix.tm_mon + 1) lt.Unix.tm_mday
    in
    let delta =
      float_of_int (want - have) *. 86400.
      -. float_of_int (lt.Unix.tm_hour * 3600 + lt.Unix.tm_min * 60 + lt.Unix.tm_sec)
    in
    if delta = 0. || tries = 0 then t else fix (t +. delta) (tries - 1)
  in
  fix t 3 *. 1000.

type stats_range = { from_ms : float option; to_ms : float; label : string }

(* Handler statsRange; [now_ms] is Date.now(). *)
let stats_range ~now_ms o =
  let to_ms = now_ms +. 1. in
  if o.all then { from_ms = None; to_ms; label = "all time" }
  else
    match o.days with
    | Some days ->
        let lt = Unix.localtime (now_ms /. 1000.) in
        let ordinal =
          days_from_civil (lt.Unix.tm_year + 1900) (lt.Unix.tm_mon + 1) lt.Unix.tm_mday
          - max 0 (days - 1)
        in
        let y, m, d = civil_from_days ordinal in
        {
          from_ms = Some (local_midnight_ms y m d);
          to_ms;
          label = (if days = 0 || days = 1 then "today" else Printf.sprintf "last %d days" days);
        }
    | None ->
        let lt = Unix.localtime (now_ms /. 1000.) in
        let current_year = lt.Unix.tm_year + 1900 in
        let year = match o.year with Some y -> y | None -> current_year in
        {
          from_ms = Some (local_midnight_ms year 1 1);
          to_ms =
            (if year = current_year then to_ms else local_midnight_ms (year + 1) 1 1);
          label =
            (if year = current_year then Printf.sprintf "%d so far" year
             else string_of_int year);
        }

(* ---------- stats: activity calendar (util/activity-calendar.ts) ---------- *)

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

type palette = { primary : string; activity : string list }

(* terminalPalette: COLORFGBG last component. *)
let terminal_palette colorfgbg =
  let background =
    match colorfgbg with
    | None -> None
    | Some value -> (
        let parts = String.split_on_char ';' value in
        let last = List.nth parts (List.length parts - 1) in
        match float_of_string_opt (trim last) with
        | Some f when f = f && abs_float f <> infinity -> Some f
        | _ -> None)
  in
  match background with
  | Some bg when bg >= 7. ->
      {
        primary = "38;2;59;125;216";
        activity =
          [ "38;2;153;169;192"; "38;2;122;155;200"; "38;2;90;140;208"; "38;2;59;125;216" ];
      }
  | Some _ ->
      {
        primary = "38;2;250;178;131";
        activity =
          [ "38;2;117;99;87"; "38;2;161;125;102"; "38;2;206;152;116"; "38;2;250;178;131" ];
      }
  | None -> { primary = "36"; activity = [ "2;36"; "36"; "1;36"; "1;96" ] }

let style color code value =
  if color then Printf.sprintf "\x1b[%sm%s\x1b[0m" code value else value

let trim_decimal value =
  let s = Printf.sprintf "%.1f" value in
  if ends_with s ".0" then String.sub s 0 (String.length s - 2) else s

let format_number value =
  if value >= 1_000_000_000. then trim_decimal (value /. 1_000_000_000.) ^ "b"
  else if value >= 1_000_000. then trim_decimal (value /. 1_000_000.) ^ "m"
  else if value >= 1_000. then trim_decimal (value /. 1_000.) ^ "k"
  else
    (* Math.round then en-US grouping *)
    let rounded = int_of_float (floor (value +. 0.5)) in
    let digits = string_of_int (abs rounded) in
    let n = String.length digits in
    let buf = Buffer.create (n + 4) in
    if rounded < 0 then Buffer.add_char buf '-';
    String.iteri
      (fun i c ->
        if i > 0 && (n - i) mod 3 = 0 then Buffer.add_char buf ',';
        Buffer.add_char buf c)
      digits;
    Buffer.contents buf

let format_percent value =
  Printf.sprintf "%.*f%%" (if value >= 10. then 1 else 2) value

let format_duration value =
  if value < 1000. then Printf.sprintf "%dms" (int_of_float (floor (value +. 0.5)))
  else trim_decimal (value /. 1000.) ^ "s"

let truncate value width =
  if utf8_len value <= width then value else utf8_slice value (width - 1) ^ "…"

type render_options = {
  label : string;
  scope : string;
  show_models : bool;
  show_tools : bool;
  show_cost : bool;
  limit : int;
  color : bool;
  width : int;
  colorfgbg : string option;
}

let render_stats (stats : stats) o =
  let colors = terminal_palette o.colorfgbg in
  let primary = "1;" ^ colors.primary in
  let metric_count value noun =
    Printf.sprintf "%s %s%s"
      (style o.color primary (format_number (float_of_int value)))
      noun
      (if value = 1 then "" else "s")
  in
  let paint_activity level =
    let glyph = [| "·"; "░"; "▒"; "▓"; "█" |].(level) in
    if not o.color then glyph
    else if level = 0 then Printf.sprintf "\x1b[2m%s\x1b[22m" glyph
    else Printf.sprintf "\x1b[%sm%s\x1b[39m" (List.nth colors.activity (level - 1)) glyph
  in
  let render_activity () =
    let calendar =
      activity_calendar ~activity:stats.activity ~from_ms:stats.range_from_ms
        ~to_ms:stats.range_to_ms ~max_weeks:(o.width - 4)
    in
    let months =
      calendar.months
      |> List.mapi (fun index (label, span) ->
             let text =
               if index = List.length calendar.months - 1 || String.length label <= span
               then label
               else ""
             in
             pad_end text span)
      |> String.concat "" |> trim_end
    in
    let weekdays = [ "Mo"; "Tu"; "We"; "Th"; "Fr"; "Sa"; "Su" ] in
    [ style o.color primary
        (if calendar.clipped then
           Printf.sprintf "activity · last %d weeks" (List.length calendar.weeks)
         else "activity");
      "   " ^ style o.color "2" months ]
    @ (weekdays
      |> List.mapi (fun day label ->
             let cells =
               calendar.weeks
               |> List.map (fun week ->
                      let level = List.nth week day in
                      if level < 0 then " " else paint_activity level)
               |> String.concat ""
             in
             [ Printf.sprintf "%s %s" (style o.color "2" label) cells ]
             @ if day = 6 then [] else [ "" ])
      |> List.concat)
    @ [ "";
        Printf.sprintf "   %s %s %s" (style o.color "2" "less")
          ([ 0; 1; 2; 3; 4 ] |> List.map paint_activity |> String.concat "")
          (style o.color "2" "more") ]
  in
  let row label value = Printf.sprintf "  %s%s" (pad_end label 20) value in
  let table_row label second third fourth =
    Printf.sprintf "%s%s%s%s"
      (pad_end (truncate label 34) 34)
      (pad_start second 10) (pad_start third 12) (pad_start fourth 12)
  in
  let render_cost () =
    let input = stats.tokens.input +. stats.tokens.cache_read +. stats.tokens.cache_write in
    let cached =
      if input = 0. then 0. else stats.tokens.cache_read /. input *. 100.
    in
    [ "COST & TOKENS";
      row "cost" (Printf.sprintf "$%.2f" stats.cost);
      row "input" (format_number stats.tokens.input);
      row "output" (format_number stats.tokens.output);
      row "reasoning" (format_number stats.tokens.reasoning);
      row "cache read" (format_number stats.tokens.cache_read);
      row "cache write" (format_number stats.tokens.cache_write);
      row "cached input" (format_percent cached) ]
  in
  let take limit items =
    let rec go n acc = function
      | [] -> List.rev acc
      | _ when n = 0 -> List.rev acc
      | x :: rest -> go (n - 1) (x :: acc) rest
    in
    go limit [] items
  in
  let render_models () =
    if stats.models = [] then [ "MODELS"; "  no model usage" ]
    else
      let models = take o.limit stats.models in
      let more = List.length stats.models - List.length models in
      let name item =
        Printf.sprintf "%s/%s%s" item.provider_id item.model_id
          (match item.variant with Some v -> "#" ^ v | None -> "")
      in
      let more_lines =
        if more > 0 then
          [ ""; Printf.sprintf "+%s more model%s" (format_number (float_of_int more))
              (if more = 1 then "" else "s") ]
        else []
      in
      if o.width < 68 then
        [ "MODELS" ]
        @ (models
          |> List.concat_map (fun item ->
                 [ truncate (name item) o.width;
                   Printf.sprintf "  %s tokens · %s steps · $%.2f"
                     (format_number (total_tokens item.tokens))
                     (format_number (float_of_int item.steps))
                     item.cost ]))
        @ more_lines
      else
        [ "MODELS"; table_row "model" "tokens" "steps" "cost" ]
        @ (models
          |> List.map (fun item ->
                 table_row (name item)
                   (format_number (total_tokens item.tokens))
                   (format_number (float_of_int item.steps))
                   (Printf.sprintf "$%.2f" item.cost)))
        @ more_lines
  in
  let render_tools () =
    match stats.tools with
    | Tools_detail (totals, usage) ->
        if usage = [] then [ "TOOL RELIABILITY"; "  no tool calls" ]
        else
          let tools = take o.limit usage in
          let more = List.length usage - List.length tools in
          let error tool =
            let terminal = tool.succeeded + tool.failed in
            if terminal = 0 then "-"
            else format_percent (float_of_int tool.failed /. float_of_int terminal *. 100.)
          in
          let p50 tool =
            match tool.duration_p50 with None -> "-" | Some v -> format_duration v
          in
          let footer =
            [ "";
              Printf.sprintf "%s finished calls · %s unfinished"
                (format_number (float_of_int (totals.t_succeeded + totals.t_failed)))
                (format_number (float_of_int totals.t_unfinished)) ]
            @ if more > 0 then
                [ Printf.sprintf "+%s more tool%s" (format_number (float_of_int more))
                    (if more = 1 then "" else "s") ]
              else []
          in
          if o.width < 68 then
            [ "TOOL RELIABILITY" ]
            @ (tools
              |> List.concat_map (fun tool ->
                     [ truncate tool.name o.width;
                       Printf.sprintf "  %s calls · %s error · %s p50"
                         (format_number (float_of_int tool.calls))
                         (error tool) (p50 tool) ]))
            @ footer
          else
            [ "TOOL RELIABILITY"; table_row "tool" "calls" "error" "p50" ]
            @ (tools
              |> List.map (fun tool ->
                     table_row tool.name
                       (format_number (float_of_int tool.calls))
                       (error tool) (p50 tool)))
            @ footer
    | _ -> [ "TOOL RELIABILITY"; "  tool details unavailable" ]
  in
  let tool_totals =
    match stats.tools with
    | Tools_none -> None
    | Tools_summary totals -> Some totals
    | Tools_detail (totals, _) -> Some totals
  in
  let tool_summary =
    match tool_totals with
    | None -> "tool stats unavailable"
    | Some totals ->
        let terminal = totals.t_succeeded + totals.t_failed in
        if terminal = 0 then "no tool calls"
        else
          Printf.sprintf "%s tool success"
            (style o.color primary
               (format_percent
                  (float_of_int totals.t_succeeded /. float_of_int terminal *. 100.)))
  in
  let details = o.show_models || o.show_tools || o.show_cost in
  let empty = stats.sessions = 0 && stats.prompts = 0 && stats.steps = 0 in
  let heading =
    Printf.sprintf "%s %s"
      (style o.color primary "opencode stats")
      (style o.color "2" (Printf.sprintf "· %s · %s" o.label o.scope))
  in
  let lines =
    if details then [ style o.color "2" (Printf.sprintf "%s · %s" o.label o.scope) ]
    else if empty then
      [ heading; ""; style o.color "2" "no activity in this range"; "";
        style o.color "2" "opencode.ai" ]
    else
      let session_line =
        [ metric_count stats.sessions "session" ]
        @ (if stats.subagents > 0 then [ metric_count stats.subagents "subagent" ] else [])
        |> String.concat " · "
      in
      [ heading; "" ]
      @ render_activity ()
      @ [ "";
          session_line;
          Printf.sprintf "%s · %s · %s"
            (metric_count stats.prompts "prompt")
            (metric_count stats.steps "step")
            (style o.color primary (format_number (total_tokens stats.tokens))
             ^ if total_tokens stats.tokens = 1. then " token" else " tokens");
          Printf.sprintf "%s · %s · best streak %s day%s" tool_summary
            (metric_count stats.active_days "active day")
            (style o.color primary (string_of_int stats.streak))
            (if stats.streak = 1 then "" else "s");
          "";
          style o.color "2" "opencode.ai" ]
  in
  let append lines section =
    lines @ (if lines <> [] then [ "" ] else []) @ section
  in
  let lines = if o.show_cost then append lines (render_cost ()) else lines in
  let lines = if o.show_models then append lines (render_models ()) else lines in
  let lines = if o.show_tools then append lines (render_tools ()) else lines in
  String.concat "\n" lines

(* stats --json: JSON.stringify(stats, null, 2); range bounds are epoch ms. *)
let tokens_json t =
  Json.Object
    [ ("input", Json.Number (Printf.sprintf "%g" t.input));
      ("output", Json.Number (Printf.sprintf "%g" t.output));
      ("reasoning", Json.Number (Printf.sprintf "%g" t.reasoning));
      ( "cache",
        Json.Object
          [ ("read", Json.Number (Printf.sprintf "%g" t.cache_read));
            ("write", Json.Number (Printf.sprintf "%g" t.cache_write)) ] ) ]

let stats_json (stats : stats) =
  let totals_json (t : tool_totals) =
    Json.Object
      [ ("calls", Json.Number (string_of_int t.t_calls));
        ("succeeded", Json.Number (string_of_int t.t_succeeded));
        ("failed", Json.Number (string_of_int t.t_failed));
        ("unfinished", Json.Number (string_of_int t.t_unfinished)) ]
  in
  let tools_json =
    match stats.tools with
    | Tools_none -> Json.Object [ ("mode", Json.String "none") ]
    | Tools_summary totals ->
        Json.Object [ ("mode", Json.String "summary"); ("totals", totals_json totals) ]
    | Tools_detail (totals, usage) ->
        Json.Object
          [ ("mode", Json.String "detail");
            ("totals", totals_json totals);
            ( "usage",
              Json.Array
                (usage
                |> List.map (fun tool ->
                       Json.Object
                         ([ ("name", Json.String tool.name);
                            ("calls", Json.Number (string_of_int tool.calls));
                            ("succeeded", Json.Number (string_of_int tool.succeeded));
                            ("failed", Json.Number (string_of_int tool.failed));
                            ("unfinished", Json.Number (string_of_int tool.unfinished)) ]
                         @ match tool.duration_p50 with
                           | None -> []
                           | Some v -> [ ("durationP50", Json.Number (Printf.sprintf "%g" v)) ]))) ) ]
  in
  Json.Object
    [ ( "range",
        Json.Object
          [ ("from", Json.Number (Printf.sprintf "%.0f" stats.range_from_ms));
            ("to", Json.Number (Printf.sprintf "%.0f" stats.range_to_ms)) ] );
      ("sessions", Json.Number (string_of_int stats.sessions));
      ("subagents", Json.Number (string_of_int stats.subagents));
      ("prompts", Json.Number (string_of_int stats.prompts));
      ("steps", Json.Number (string_of_int stats.steps));
      ("tokens", tokens_json stats.tokens);
      ("cost", Json.Number (Printf.sprintf "%g" stats.cost));
      ("tools", tools_json);
      ("activeDays", Json.Number (string_of_int stats.active_days));
      ("streak", Json.Number (string_of_int stats.streak));
      ( "activity",
        Json.Array
          (stats.activity
          |> List.map (fun a ->
                 Json.Object
                   [ ("date", Json.String a.date);
                     ("steps", Json.Number (string_of_int a.steps)) ])) );
      ( "models",
        Json.Array
          (stats.models
          |> List.map (fun item ->
                 Json.Object
                   [ ( "model",
                       Json.Object
                         ([ ("id", Json.String item.model_id);
                            ("providerID", Json.String item.provider_id) ]
                         @ match item.variant with
                           | None -> []
                           | Some v -> [ ("variant", Json.String v) ]) );
                     ("steps", Json.Number (string_of_int item.steps));
                     ("tokens", tokens_json item.tokens);
                     ("cost", Json.Number (Printf.sprintf "%g" item.cost)) ])) ) ]

(* Parse the session.stats API payload (same shape stats_json
   emits) for stats --server. *)
let stats_of_json json =
  let num name value =
    match Json.find name value with
    | Some (Json.Number raw) -> float_of_string_opt raw
    | _ -> None
  in
  let int name value =
    Option.map int_of_float (num name value)
  in
  let tokens_of value =
    match value with
    | Some tokens ->
        let cache = Json.find "cache" tokens in
        {
          input = Option.value (num "input" tokens) ~default:0.;
          output = Option.value (num "output" tokens) ~default:0.;
          reasoning = Option.value (num "reasoning" tokens) ~default:0.;
          cache_read =
            (match cache with
             | Some cache -> Option.value (num "read" cache) ~default:0.
             | None -> 0.);
          cache_write =
            (match cache with
             | Some cache -> Option.value (num "write" cache) ~default:0.
             | None -> 0.);
        }
    | None -> zero_tokens
  in
  let totals_of value =
    {
      t_calls = Option.value (int "calls" value) ~default:0;
      t_succeeded = Option.value (int "succeeded" value) ~default:0;
      t_failed = Option.value (int "failed" value) ~default:0;
      t_unfinished = Option.value (int "unfinished" value) ~default:0;
    }
  in
  let tools =
    match Json.find "tools" json with
    | Some tools -> (
        match Json.find "mode" tools with
        | Some (Json.String "detail") ->
            let usage =
              match Json.find "usage" tools with
              | Some (Json.Array rows) ->
                  List.filter_map
                    (fun row ->
                      match Json.find "name" row with
                      | Some (Json.String name) ->
                          Some
                            {
                              name;
                              calls =
                                Option.value (int "calls" row) ~default:0;
                              succeeded =
                                Option.value (int "succeeded" row)
                                  ~default:0;
                              failed =
                                Option.value (int "failed" row) ~default:0;
                              unfinished =
                                Option.value (int "unfinished" row)
                                  ~default:0;
                              duration_p50 = num "durationP50" row;
                            }
                      | _ -> None)
                    rows
              | _ -> []
            in
            Tools_detail
              ( totals_of
                  (Option.value (Json.find "totals" tools)
                     ~default:Json.Null),
                usage )
        | Some (Json.String "summary") ->
            Tools_summary
              (totals_of
                 (Option.value (Json.find "totals" tools) ~default:Json.Null))
        | _ -> Tools_none)
    | None -> Tools_none
  in
  let range = Json.find "range" json in
  {
    range_from_ms =
      (match range with
       | Some range -> Option.value (num "from" range) ~default:0.
       | None -> 0.);
    range_to_ms =
      (match range with
       | Some range -> Option.value (num "to" range) ~default:0.
       | None -> 0.);
    sessions = Option.value (int "sessions" json) ~default:0;
    subagents = Option.value (int "subagents" json) ~default:0;
    prompts = Option.value (int "prompts" json) ~default:0;
    steps = Option.value (int "steps" json) ~default:0;
    tokens = tokens_of (Json.find "tokens" json);
    cost = Option.value (num "cost" json) ~default:0.;
    tools;
    active_days = Option.value (int "activeDays" json) ~default:0;
    streak = Option.value (int "streak" json) ~default:0;
    activity =
      (match Json.find "activity" json with
       | Some (Json.Array rows) ->
           List.filter_map
             (fun row ->
               match Json.find "date" row with
               | Some (Json.String date) ->
                   Some
                     {
                       date;
                       steps = Option.value (int "steps" row) ~default:0;
                     }
               | _ -> None)
             rows
       | _ -> []);
    models =
      (match Json.find "models" json with
       | Some (Json.Array rows) ->
           List.filter_map
             (fun row ->
               match Json.find "model" row with
               | Some model -> (
                   match
                     (Json.find "id" model, Json.find "providerID" model)
                   with
                   | Some (Json.String model_id), Some (Json.String provider_id)
                     ->
                       Some
                         {
                           provider_id;
                           model_id;
                           variant =
                             (match Json.find "variant" model with
                              | Some (Json.String v) -> Some v
                              | _ -> None);
                           steps =
                             Option.value (int "steps" row) ~default:0;
                           tokens = tokens_of (Json.find "tokens" row);
                           cost =
                             Option.value (num "cost" row) ~default:0.;
                         }
                   | _ -> None)
               | None -> None)
             rows
       | _ -> []);
  }

let stats_output stats o ~label ~color ~width ~colorfgbg =
  if o.json then Json.to_string_pretty (stats_json stats)
  else
    render_stats stats
      {
        label;
        scope = stats_scope o.project;
        show_models = o.models || o.full;
        show_tools = o.tools || o.full;
        show_cost = o.cost || o.full;
        limit = o.limit;
        color;
        width;
        colorfgbg;
      }

(* Handler request failure wording. *)
let stats_request_error ~url = Printf.sprintf "Could not reach server at %s" url

(* ---------- debug ---------- *)

(* debug paths: key padded to 10, single space, value. *)
let debug_paths_output paths name =
  match name with
  | Some name -> (
      match Global_paths.get paths name with
      | Some value -> Ok value
      | None ->
          Error
            (Printf.sprintf
               "Invalid value for argument <name>: \"%s\". Expected: \"db\" | \"home\" | \
                \"data\" | \"config\" | \"cache\" | \"state\" | \"tmp\" | \"bin\" | \"log\" | \
                \"repos\""
               name))
  | None ->
      Ok
        (Global_paths.entries paths
        |> List.map (fun (key, value) -> Printf.sprintf "%s %s" (pad_end key 10) value)
        |> String.concat "\n")

(* debug/redact.ts *)
let secret_name key =
  let k = lowercase key in
  let api_key =
    (* /api.?key/ *)
    let n = String.length k in
    let rec go i =
      if i + 6 > n then false
      else if String.sub k i 3 = "api" && String.sub k (i + 4) 3 = "key" then true
      else if i + 7 <= n && String.sub k i 3 = "api" && String.sub k (i + 4) 3 = "key"
      then true
      else go (i + 1)
    in
    contains_sub k "apikey" || go 0
  in
  let private_key =
    contains_sub k "privatekey"
    || (contains_sub k "private" && contains_sub k "key")
  in
  api_key || private_key || contains_sub k "secret" || contains_sub k "password"
  || ends_with k "token" || ends_with k "authorization" || ends_with k "cookie"
  || contains_sub k "credential"

let url_has_secret value =
  (* Returns Some true when the URL must be redacted, Some false when it is a
     parseable http(s) URL without secrets, None when not http(s). *)
  let lower = lowercase value in
  if not (starts_with lower "http://" || starts_with lower "https://") then None
  else
    let rest =
      let i = String.index value '/' in
      String.sub value (i + 2) (String.length value - i - 2)
    in
    if rest = "" || contains_sub rest " " then Some true
    else
      let authority, query =
        match String.index_opt rest '?' with
        | Some i ->
            ( String.sub rest 0 (i),
              Some (String.sub rest (i + 1) (String.length rest - i - 1)) )
        | None -> (rest, None)
      in
      let authority =
        match String.index_opt authority '/' with
        | Some i -> String.sub authority 0 i
        | None -> authority
      in
      if authority = "" then Some true
      else if contains_sub authority "@" then Some true
      else
        match query with
        | None -> Some false
        | Some q ->
            let names =
              String.split_on_char '&' q
              |> List.map (fun pair ->
                     match String.index_opt pair '=' with
                     | Some i -> String.sub pair 0 i
                     | None -> pair)
            in
            Some (List.exists secret_name names)

let rec redact_config ?(headers = false) value =
  match value with
  | Json.Array items -> Json.Array (List.map (redact_config ~headers) items)
  | Json.Object fields ->
      Json.Object
        (fields
        |> List.map (fun (key, item) ->
               match item with
               | Json.String _ when headers || secret_name key ->
                   (key, Json.String "***")
               | Json.String s -> (
                   match url_has_secret s with
                   | Some true -> (key, Json.String "***")
                   | _ ->
                       ( key,
                         redact_config ~headers:(headers || lowercase key = "headers") item ))
               | _ ->
                   ( key,
                     redact_config ~headers:(headers || lowercase key = "headers") item )))
  | other -> other

(* debug config: pretty JSON of redacted config entries. *)
let debug_config_output entries = Json.to_string_pretty (redact_config entries)

(* debug agents: sorted by id (localeCompare), pretty. *)
let debug_agents_output agents =
  let id_of = function
    | Json.Object fields -> (
        match List.assoc_opt "id" fields with Some (Json.String id) -> id | _ -> "")
    | _ -> ""
  in
  agents
  |> List.sort (fun a b -> Fuzzy.locale_compare (id_of a) (id_of b))
  |> fun sorted -> Json.to_string_pretty (Json.Array sorted)

(* debug heap-dump messages and directory resolution. *)
let heap_dump_no_server_error =
  "No background server is running. Pass --server <url> to capture a server started \
   another way."

let heap_dump_unsupported_error url =
  Printf.sprintf
    "The server at %s does not support heap dumps. Update and restart it first." url

let heap_dump_ignored_directory_warning =
  "The server ignored --directory. Update and restart it to choose where snapshots go."

let heap_dump_directory ~cwd directory =
  match directory with
  | None -> None
  | Some dir ->
      if String.length dir > 0 && dir.[0] = '/' then Some dir
      else Some (Global_paths.join cwd dir)

let heap_dump_directory_ignored ~directory ~snapshot_path =
  match directory with
  | None -> false
  | Some dir ->
      let windows =
        String.length snapshot_path >= 2
        && ((snapshot_path.[1] = ':' && snapshot_path.[0] >= 'A' && snapshot_path.[0] <= 'z')
           || starts_with snapshot_path "\\\\")
      in
      let sep = if windows then '\\' else '/' in
      let basename =
        match String.rindex_opt snapshot_path sep with
        | Some i -> String.sub snapshot_path (i + 1) (String.length snapshot_path - i - 1)
        | None -> snapshot_path
      in
      let joined =
        if ends_with dir (String.make 1 sep) then dir ^ basename
        else dir ^ String.make 1 sep ^ basename
      in
      joined <> snapshot_path

(* ---------- upgrade (services/updater.ts, handlers/upgrade.ts) ---------- *)

type method_ = Curl | Npm | Pnpm | Bun | Yarn | Vp | Brew | Winget

let methods = [ Curl; Npm; Pnpm; Bun; Yarn; Vp; Brew; Winget ]

let method_name = function
  | Curl -> "curl"
  | Npm -> "npm"
  | Pnpm -> "pnpm"
  | Bun -> "bun"
  | Yarn -> "yarn"
  | Vp -> "vp"
  | Brew -> "brew"
  | Winget -> "winget"

let method_of_string s =
  List.find_opt (fun m -> method_name m = s) methods

let install_name = function
  | Curl -> "The OpenCode installer"
  | Npm -> "npm"
  | Pnpm -> "pnpm"
  | Bun -> "Bun"
  | Yarn -> "Yarn"
  | Vp -> "Vite+"
  | Brew -> "Homebrew"
  | Winget -> "WinGet"

type upgrade_error = {
  title : string;
  detail : string;
  command : string option;
  retry : string;
}

(* updater-action.ts parseReleaseVersion *)
type release_version = { major : string; core : string; prerelease : string list }

let is_digits s =
  s <> ""
  && String.for_all (fun c -> c >= '0' && c <= '9') s

let is_ident s =
  s <> ""
  && String.for_all
       (fun c ->
         (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
         || c = '-')
       s

let parse_release_version input =
  if String.length input > 256 then None
  else
    let s = trim input in
    let s = if starts_with s "v" then String.sub s 1 (String.length s - 1) else s in
    let core_part, rest =
      match String.index_opt s '-' with
      | Some i -> (String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1)))
      | None -> (
          match String.index_opt s '+' with
          | Some i -> (String.sub s 0 i, Some ("+" ^ String.sub s (i + 1) (String.length s - i - 1)))
          | None -> (s, None))
    in
    let prerelease_part, build_part =
      match rest with
      | None -> (None, None)
      | Some r when starts_with r "+" ->
          (None, Some (String.sub r 1 (String.length r - 1)))
      | Some r -> (
          match String.index_opt r '+' with
          | Some i ->
              ( Some (String.sub r 0 i),
                Some (String.sub r (i + 1) (String.length r - i - 1)) )
          | None -> (Some r, None))
    in
    let invalid_component value =
      (String.length value > 1 && value.[0] = '0')
      || String.length value > 16
      || (String.length value = 16 && value > "9007199254740991")
    in
    match String.split_on_char '.' core_part with
    | [ major; minor; patch ]
      when is_digits major && is_digits minor && is_digits patch
           && not (invalid_component major)
           && not (invalid_component minor)
           && not (invalid_component patch) ->
        let prerelease =
          match prerelease_part with
          | None -> Some []
          | Some p ->
              let parts = String.split_on_char '.' p in
              if
                List.for_all
                  (fun id ->
                    is_ident id
                    && not
                         (String.length id > 1 && id.[0] = '0' && is_digits id))
                  parts
              then Some parts
              else None
        in
        let build_ok =
          match build_part with
          | None -> true
          | Some b -> List.for_all is_ident (String.split_on_char '.' b)
        in
        (match prerelease with
         | Some prerelease when build_ok ->
             Some { major; core = major ^ "." ^ minor ^ "." ^ patch; prerelease }
         | _ -> None)
    | _ -> None

let same_release a b =
  a.core = b.core
  && List.length a.prerelease = List.length b.prerelease
  && List.for_all2
       (fun x y ->
         x = y
         || (is_digits x && is_digits y
            && float_of_string x = float_of_string y))
       a.prerelease b.prerelease

type policy = Policy_disable | Policy_notify | Policy_auto
type update_action = Action_none | Action_notify | Action_auto

let update_action ~current ~latest policy =
  if policy = Policy_disable then Action_none
  else
    match (parse_release_version current, parse_release_version latest) with
    | Some c, Some l when not (same_release c l) -> (
        match policy with
        | Policy_notify -> Action_notify
        | Policy_auto -> Action_auto
        | Policy_disable -> Action_none)
    | _ -> Action_none

let normalize_version target =
  let s = trim target in
  if starts_with s "v" then String.sub s 1 (String.length s - 1) else s

(* Release lookup URL (updater release()). *)
let release_url ~channel ~artifact ~method_ ~current ~brew_core =
  if brew_core then "https://formulae.brew.sh/api/formula/opencode.json"
  else
    let distribution = if method_ = Some Brew then "homebrew" else "npm" in
    Printf.sprintf "https://opencode.ai/update/api/%s/%s/%s?current=%s" channel
      artifact distribution current

let winget_package = "Anomaly.OpenCode"

let winget_args =
  [ "--id"; winget_package; "--exact"; "--source"; "winget";
    "--accept-source-agreements"; "--disable-interactivity" ]

(* removalCommand; [package] is the installed package name when known. *)
let removal_command ~npm ~npm_prefix_args ~package method_ =
  match method_ with
  | Winget -> Some ("winget" :: "uninstall" :: winget_args)
  | Curl | Brew -> None
  | _ -> (
      match package with
      | None -> None
      | Some pkg -> (
          match method_ with
          | Npm -> Some ([ npm; "uninstall"; "--global" ] @ npm_prefix_args @ [ pkg ])
          | Pnpm -> Some [ "pnpm"; "remove"; "--global"; pkg ]
          | Bun -> Some [ "bun"; "remove"; "--global"; pkg ]
          | Yarn -> Some [ "yarn"; "global"; "remove"; pkg ]
          | Vp -> Some [ "vp"; "uninstall"; "-g"; pkg ]
          | Curl | Brew | Winget -> None))

type upgrade_command = {
  command : string list;
  display_command : string list;
  title : string option;
  retry : string option;
}

(* Command construction from updater upgrade(). [package] is the release
   package (or "opencode" for brew core, winget package for winget);
   [installed_package] the currently installed one when known. *)
let upgrade_commands ~method_ ~version ~package ~installed_package ~artifact ~npm
    ~npm_prefix_args ~bash ~installer ~cache_dir =
  let target = package ^ "@" ^ version in
  let plain command =
    { command; display_command = command; title = None; retry = None }
  in
  match method_ with
  | Bun ->
      [ { command =
            [ "bun"; "install"; "--global"; "--trust"; "--cache-dir"; cache_dir; target ];
          display_command = [ "bun"; "install"; "--global"; "--trust"; target ];
          title = None;
          retry = None } ]
  | Curl ->
      [ { command = [ "curl"; "-fsSL"; "-o"; installer; "https://opencode.ai/v2/install" ];
          display_command = [ "curl"; "-fsSL"; "https://opencode.ai/v2/install" ];
          title = Some "Could not download the OpenCode installer";
          retry = Some "Check your network, then run opencode upgrade again." };
        { command = [ bash; installer; "--version"; version; "--no-modify-path" ];
          display_command = [ "opencode"; "upgrade"; version; "--method"; "curl" ];
          title = Some "The OpenCode installer failed";
          retry = None } ]
  | Brew -> [ plain [ "brew"; "upgrade"; package ] ]
  | Winget ->
      [ plain
          ([ "winget"; "upgrade" ] @ winget_args
          @ [ "--version"; version; "--silent"; "--accept-package-agreements" ]) ]
  | Npm ->
      let force =
        (artifact = "cli"
        && not
             (match installed_package with
              | Some p -> ends_with p "/cli-node"
              | None -> false))
        || (match installed_package with Some p -> p <> package | None -> false)
      in
      [ plain
          ([ npm; "install"; "--global" ] @ npm_prefix_args
          @ [ "--allow-scripts=" ^ package ]
          @ (if force then [ "--force" ] else [])
          @ [ target ]) ]
  | Pnpm -> [ plain [ "pnpm"; "add"; "--global"; "--allow-build=" ^ package; target ] ]
  | Yarn -> [ plain [ "yarn"; "global"; "add"; target ] ]
  | Vp ->
      if match installed_package with Some p -> p <> package | None -> false then
        [ plain [ "vp"; "install"; "-g"; "--force"; target ] ]
      else [ plain [ "vp"; "update"; "-g"; target ] ]

let upgrade_migration_error ~method_ ~package ~version ~installed_package =
  match (method_, installed_package) with
  | (Pnpm | Yarn), Some installed when installed <> package ->
      Some
        (Printf.sprintf "Reinstall %s@%s with %s to migrate from %s." package version
           (method_name method_) installed)
  | _ -> None

let managed_error ~owner_name ~owner_command ~target =
  {
    title = Printf.sprintf "OpenCode is managed by %s" owner_name;
    detail =
      Printf.sprintf
        "This copy was installed with %s, which keeps its own record of the installed \
         version, so OpenCode won't update it directly."
        owner_name;
    command = Some (owner_command ^ target);
    retry = "Run the command above, then restart OpenCode.";
  }

let managed_message (error : upgrade_error) =
  Printf.sprintf "%s. Update it with %s" error.title
    (match error.command with Some c -> c | None -> "")

let could_not_detect_method_error =
  "Could not detect the installation method. Pass --method to choose how to upgrade \
   OpenCode."

let could_not_detect_method_check_message =
  "Could not detect the installation method. Update with your package manager or \
   download the latest release."

(* conciseDetail / resultDetail *)
let strip_vt s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i >= n then ()
    else if s.[i] = '\x1b' && i + 1 < n && s.[i + 1] = '[' then (
      let j = ref (i + 2) in
      while !j < n && not (s.[!j] >= '@' && s.[!j] <= '~') do
        incr j
      done;
      go (min n (!j + 1)))
    else if s.[i] = '\x1b' && i + 1 < n && s.[i + 1] = ']' then (
      let j = ref (i + 2) in
      while !j < n && s.[!j] <> '\x07' do
        incr j
      done;
      go (min n (!j + 1)))
    else (
      Buffer.add_char buf s.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents buf

let concise_detail input =
  let lines =
    strip_vt input |> trim |> replace_all "\r" "\n" |> split_lines
    |> List.map trim_end
    |> List.filter (fun line -> trim line <> "")
  in
  let tail =
    let rec drop n = function
      | [] -> []
      | _ :: rest when n > 0 -> drop (n - 1) rest
      | items -> items
    in
    drop (max 0 (List.length lines - 12)) lines
  in
  let tail_text = String.concat "\n" tail in
  let clipped = String.length tail_text > 2000 in
  let detail =
    if clipped then
      "…" ^ String.sub tail_text (String.length tail_text - 1999) 1999
    else tail_text
  in
  if detail = "" then None
  else if List.length lines <= 12 && not clipped then Some detail
  else Some (detail ^ "\n\nOutput shortened to the last 12 lines.")

let result_detail ~code ~stdout ~stderr =
  match concise_detail stderr with
  | Some d -> d
  | None -> (
      match concise_detail stdout with
      | Some d -> d
      | None ->
          Printf.sprintf "The command exited with code %d without any error output." code)

(* handlers/upgrade.ts formatUpgradeError *)
let wrap_text value width =
  split_lines value
  |> List.concat_map (fun source ->
         if utf8_len source <= width then [ source ]
         else
           let words =
             String.split_on_char ' ' source
             |> List.concat_map (String.split_on_char '\t')
             |> List.filter (fun w -> w <> "")
           in
           let rec go acc current = function
             | [] -> List.rev (if current = "" then acc else current :: acc)
             | word :: rest ->
                 if current = "" then go acc word rest
                 else if utf8_len current + utf8_len word + 1 > width then
                   go (current :: acc) word rest
                 else go acc (current ^ " " ^ word) rest
           in
           go [] "" words)

let format_upgrade_error ~width (error : upgrade_error) =
  let clean value = strip_vt value |> replace_all "\r" "" |> trim in
  let line value =
    clean value |> String.split_on_char ' '
    |> List.concat_map (String.split_on_char '\t')
    |> List.concat_map (String.split_on_char '\n')
    |> List.filter (fun w -> w <> "")
    |> String.concat " "
  in
  let field label value =
    let prefix = pad_end label 9 in
    let field_width = max 24 (min 61 (width - String.length prefix - 10)) in
    wrap_text value field_width
    |> List.mapi (fun index l ->
           (if index = 0 then prefix else String.make (String.length prefix) ' ') ^ l)
    |> String.concat "\n"
  in
  let detail = wrap_text (clean error.detail) (max 24 (width - 7)) |> String.concat "\n" in
  [ line error.title; ""; detail ]
  @ (match error.command with
     | Some command -> [ ""; field "Command" (line command) ]
     | None -> [])
  @ [ field "Retry" (line error.retry) ]
  |> String.concat "\n"

(* Handler message sequence (clack intro/log/outro text). *)
type upgrade_plan =
  | Upgrade_error of string
  | Upgrade_skipped of string list
  | Upgrade_run of { lines : string list; method_ : method_; version : string }

let plan_upgrade ~current ~requested_method ~detected_method ~managed ~target ~latest =
  match (match requested_method with Some m -> Some m | None -> detected_method) with
  | None ->
      Upgrade_error
        (match managed with
         | Some error -> format_upgrade_error ~width:80 error
         | None -> could_not_detect_method_error)
  | Some method_ ->
      let target = match target with Some t -> t | None -> latest in
      let version = normalize_version target in
      let using = Printf.sprintf "Using method: %s" (method_name method_) in
      if version = current then
        Upgrade_skipped
          [ "Upgrade"; using;
            Printf.sprintf "OpenCode upgrade skipped: %s is already installed" version;
            "Done" ]
      else
        Upgrade_run
          {
            lines =
              [ "Upgrade"; using;
                Printf.sprintf "From %s → %s" current version;
                "Upgrading..." ];
            method_;
            version;
          }

let upgrade_complete_lines = [ "Upgrade complete"; "Done" ]
let upgrade_failed_lines = [ "Upgrade failed" ]

(* ---------- uninstall (handlers/uninstall.ts) ---------- *)

let is_service_registration name =
  starts_with name "service"
  && ends_with name ".json"
  &&
  let middle =
    String.sub name 7 (String.length name - 7 - 5)
  in
  middle = "" || starts_with middle "-"

let clean_shell_config content =
  let lines = split_lines content in
  let entry line =
    let t = trim line in
    (starts_with t "export PATH=" || starts_with t "fish_add_path ")
    && contains_sub line ".opencode/bin"
  in
  lines
  |> List.mapi (fun index line -> (index, line))
  |> List.filter (fun (index, line) ->
         (not (entry line))
         && not
              (trim line = "# opencode"
              && entry (match List.nth_opt lines (index + 1) with Some l -> l | None -> "")))
  |> List.map snd
  |> String.concat "\n"

let shell_config_candidates ~home ~xdg_config ~zdotdir ~shell =
  let join = Global_paths.join in
  let join_all = Global_paths.join_all in
  let candidates =
    match shell with
    | "fish" ->
        [ join_all home [ ".config"; "fish"; "config.fish" ];
          join_all xdg_config [ "fish"; "config.fish" ] ]
    | "zsh" ->
        [ join zdotdir ".zshrc"; join zdotdir ".zshenv";
          join_all xdg_config [ "zsh"; ".zshrc" ];
          join_all xdg_config [ "zsh"; ".zshenv" ] ]
    | "ash" | "sh" -> [ join home ".ashrc"; join home ".profile" ]
    | _ ->
        [ join home ".bashrc"; join home ".bash_profile"; join home ".profile";
          join_all xdg_config [ "bash"; ".bashrc" ];
          join_all xdg_config [ "bash"; ".bash_profile" ] ]
  in
  List.sort_uniq String.compare candidates
  |> fun sorted ->
  (* JS Set keeps first-seen order; restore it. *)
  List.filter (fun c -> List.mem c sorted) candidates
  |> List.fold_left
       (fun acc c -> if List.mem c acc then acc else acc @ [ c ])
       []

type uninstall_plan_input = {
  method_ : method_ option;
  cache : string;
  cache_exists : bool;
  state : string;
  services : string list;
  shell_files : string list;
  removal : string list option;
  exec_path : string;
}

(* Lines printed before the dry-run/confirm branch. *)
let uninstall_plan_lines input =
  [ "Uninstall OpenCode";
    Printf.sprintf "Installation method: %s"
      (match input.method_ with Some m -> method_name m | None -> "unknown");
    "The following global files will be removed (shared by OpenCode versions and \
     channels):" ]
  @ (if input.cache_exists then [ "  Cache: " ^ input.cache ] else [])
  @ (input.services
    |> List.map (fun name ->
           "  Stop background service and persistent terminals: "
           ^ Global_paths.join input.state name))
  @ (input.shell_files |> List.map (fun file -> "  Shell PATH: " ^ file))
  @ (match input.removal with
     | Some command -> [ "  Package: " ^ String.concat " " command ]
     | None -> [])
  @ (if input.method_ = Some Curl then
       [ "  Binary (manual removal): " ^ input.exec_path ]
     else [])
  @ if input.method_ = None then
      [ "Could not detect the installation method. Remove the installation manually \
         after cleanup." ]
    else []

let uninstall_dry_run_lines = [ "Dry run - no changes made"; "Done" ]
let uninstall_cancelled_lines = [ "Cancelled" ]
let uninstall_confirm_message = "Are you sure you want to uninstall?"

let uninstall_noninteractive_error =
  "Use --force to uninstall without an interactive terminal, or --dry-run to preview."

let uninstall_binary_removal_lines exec_path =
  [ "To finish removing the binary, run:";
    Printf.sprintf "  rm '%s'" (replace_all "'" "'\\''" exec_path) ]
