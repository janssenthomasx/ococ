let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let sanitize_channel channel =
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

let is_alnum c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

let channel_of ~env_channel ~env_version ~branch =
  match env_channel with
  | Some channel when channel <> "" -> channel
  | _ -> (
      match env_version with
      | Some version when version <> "" && not (starts_with version "0.0.0-") ->
          "latest"
      | _ ->
          let branch = String.trim branch in
          if branch = "" then "detached"
          else
            let channel = sanitize_channel branch in
            if channel <> "" && is_alnum channel.[0] then channel
            else "branch-" ^ channel)

let is_preview channel = channel <> "latest"

let preview_build_number ~run_number ~run_attempt ~now_iso =
  match run_number with
  | Some run when run <> "" -> (
      match run_attempt with
      | Some attempt when attempt <> "" && attempt <> "1" ->
          run ^ "." ^ attempt
      | _ -> run)
  | _ ->
      let head =
        if String.length now_iso >= 16 then String.sub now_iso 0 16 else now_iso
      in
      String.concat ""
        (List.filter_map
           (fun c ->
             if c = '-' || c = ':' || c = 'T' then None
             else Some (String.make 1 c))
           (List.init (String.length head) (String.get head)))

let version_of ~env_version ~channel ~build_number =
  match env_version with
  | Some version when version <> "" -> Ok version
  | _ ->
      if not (is_preview channel) then
        Error "OPENCODE_VERSION is required for latest-channel builds"
      else Ok (Printf.sprintf "0.0.0-%s-%s" channel build_number)
