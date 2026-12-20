(* Verbatim extraction of Identity.parse_iso8601_ms from lib/identity.ml
   (lines 915-974), the only Identity surface lib/usage_limits.ml
   touches. The full identity.ml closure is a later slice. *)

let parse_iso8601_ms text =
  (* YYYY-MM-DD[T ]HH:MM:SS(.fff)?(Z|+HH:MM|-HH:MM)? *)
  try
    let int_at start len = int_of_string (String.sub text start len) in
    if String.length text < 19 then None
    else
      let year = int_at 0 4 and month = int_at 5 2 and day = int_at 8 2 in
      let hour = int_at 11 2 and minute = int_at 14 2 in
      let second = int_at 17 2 in
      let rest =
        String.sub text 19 (String.length text - 19)
      in
      let fraction_ms, rest =
        if String.length rest > 0 && rest.[0] = '.' then
          let digits = ref 0 in
          while
            1 + !digits < String.length rest
            && rest.[1 + !digits] >= '0' && rest.[1 + !digits] <= '9'
          do
            incr digits
          done;
          let frac =
            String.sub rest 1 !digits
          in
          let padded = frac ^ String.make (max 0 (3 - String.length frac)) '0' in
          ( int_of_string (String.sub padded 0 3),
            String.sub rest (1 + !digits)
              (String.length rest - 1 - !digits) )
        else (0, rest)
      in
      let offset_ms =
        match rest with
        | "" | "Z" | "z" -> 0
        | _ when String.length rest >= 3
                 && (rest.[0] = '+' || rest.[0] = '-') ->
            let sign = if rest.[0] = '-' then -1 else 1 in
            let body =
              String.concat "" (String.split_on_char ':' (String.sub rest 1 (String.length rest - 1)))
            in
            let hours = int_of_string (String.sub body 0 2) in
            let minutes =
              if String.length body >= 4 then
                int_of_string (String.sub body 2 2)
              else 0
            in
            sign * ((hours * 60 + minutes) * 60 * 1000)
        | _ -> raise Exit
      in
      (* Days since epoch (Howard Hinnant's algorithm). *)
      let y = if month <= 2 then year - 1 else year in
      let era = (if y >= 0 then y else y - 399) / 400 in
      let yoe = y - (era * 400) in
      let mp = (month + 9) mod 12 in
      let doy = ((153 * mp + 2) / 5) + day - 1 in
      let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
      let days = (era * 146097) + doe - 719468 in
      Some
        ((((days * 24 + hour) * 60 + minute) * 60 + second) * 1000
         + fraction_ms - offset_ms)
  with _ -> None
