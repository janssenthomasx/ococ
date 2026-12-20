let downloaded_rg _bin =
  match Sys.getenv_opt "TG_DOWNLOADED" with
  | None | Some "" -> None
  | Some "EMPTY" -> Some ""
  | Some v -> Some v
