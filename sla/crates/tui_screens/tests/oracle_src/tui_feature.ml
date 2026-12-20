(* Face of lib/tui_feature.ml: verbatim diff_file,
   plugin_entry, stats_input, update_notification types. *)

type diff_file = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : string; (* added | deleted | modified *)
}

type plugin_entry = {
  key : string;
  runtime : [ `Tui | `Server ];
  internal : bool;
  id : string option;
  target : string;
  status : string; (* active | inactive | failed *)
  error : string option;
  error_ref : string option; (* server failed state.ref *)
  version : string option;
  outdated : bool;
  updating : bool;
  local : bool;
  package_target : string option;
}

type stats_input = {
  tokens : float;
  streak : int;
  active_days : int;
  sessions : int;
  activity : Stats_debug.activity list;
  range_from_ms : float;
  range_to_ms : float;
}

type update_notification = {
  kind : [ `Available | `Installed ];
  version : string;
  remote : bool;
}
