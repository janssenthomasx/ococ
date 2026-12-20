(* Stub of lib/effort_updates.ml: claude_version verbatim.
   The effort-marker lowering rest of the module is not on
   provider_anthropic surface. *)

let claude_version id =
  let id = String.lowercase_ascii id in
  let n = String.length id in
  let is_digit c = c >= '0' && c <= '9' in
  let is_alpha c = c >= 'a' && c <= 'z' in
  let starts_at i prefix =
    let m = String.length prefix in
    i + m <= n && String.sub id i m = prefix
  in
  let rec scan i =
    if i >= n then None
    else if
      (i = 0 || id.[i - 1] = '.' || id.[i - 1] = '/')
      && starts_at i "claude-"
    then (
      let j = ref (i + 7) in
      while !j < n && is_alpha id.[!j] do
        incr j
      done;
      if !j = i + 7 || !j >= n || id.[!j] <> '-' then scan (i + 1)
      else
        let family = String.sub id (i + 7) (!j - i - 7) in
        let k = ref (!j + 1) in
        while !k < n && is_digit id.[!k] do
          incr k
        done;
        if !k = !j + 1 then scan (i + 1)
        else
          let major =
            int_of_string (String.sub id (!j + 1) (!k - !j - 1))
          in
          (* optional minor: [.-](\d{1,2}) followed by ($|[-:@]); the
             regex backtracks to no-minor when that fails *)
          let minor, after =
            if !k < n && (id.[!k] = '.' || id.[!k] = '-') then
              let m = ref (!k + 1) in
              while !m < n && is_digit id.[!m] && !m - !k <= 2 do
                incr m
              done;
              if !m > !k + 1 && (!m >= n || id.[!m] = '-' || id.[!m] = ':' || id.[!m] = '@')
              then
                ( int_of_string (String.sub id (!k + 1) (!m - !k - 1)),
                  !m )
              else (0, !k)
            else (0, !k)
          in
          if after >= n || id.[after] = '-' || id.[after] = ':' || id.[after] = '@'
          then Some (family, major, minor)
          else scan (i + 1))
    else scan (i + 1)
  in
  scan 0

