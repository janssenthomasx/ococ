(* Verbatim extract of lib/reference.ml: source/info types (10-29 in file = type source at 10). *)
type source =
  | Local of {
      path : string;
      description : string option;
      hidden : bool option;
    }
  | Git of {
      repository : string;
      branch : string option;
      description : string option;
      hidden : bool option;
    }

type info = {
  name : string;
  path : string;
  description : string option;
  hidden : bool option;
  source : source;
}
