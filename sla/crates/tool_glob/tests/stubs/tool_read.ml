(* Differential stub: resolve_target returns a target whose
   external_directory comes from TG_EXT ("" = internal,
   "res" / "res|save" = external). *)
let resolve_target ~cwd ?project_directory ?home ?kind path =
  ignore (cwd, project_directory, home, kind);
  let external_directory =
    match Sys.getenv_opt "TG_EXT" with
    | None | Some "" -> None
    | Some v -> (
        match String.split_on_char '|' v with
        | [ r ] ->
            Some
              { File_access.action = "external_directory"; resource = r; save = None }
        | r :: s :: _ ->
            Some
              {
                File_access.action = "external_directory";
                resource = r;
                save = Some s;
              }
        | [] -> None)
  in
  { File_access.resource = path; external_directory }
