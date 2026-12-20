(* Differential stub for File_access: only the surface Tool_glob
   touches. External-directory resolution is injected via TG_EXT. *)
type kind = Directory | File | Other

type external_directory = {
  action : string;
  resource : string;
  save : string option;
}

type target = {
  resource : string;
  external_directory : external_directory option;
}
