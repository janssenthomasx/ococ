(* Logging.file (util/src/observability/logging.ts): local installs
   log to a channel-specific file, others to opencode.log. *)

let file ?(local = true) ?(channel = "local") () =
  let log = (Global_paths.current ()).log in
  if not local then Filename.concat log "opencode.log"
  else
    let sanitized =
      String.map
        (fun c ->
          if
            (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || (c >= '0' && c <= '9')
            || c = '.' || c = '_' || c = '-'
          then c
          else '-')
        channel
    in
    Filename.concat log ("opencode-" ^ sanitized ^ ".log")
