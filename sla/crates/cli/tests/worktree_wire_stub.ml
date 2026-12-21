type wiring = { root : string; service : Worktree.service }
type location = { directory : string; root : string }
let handle _wiring _request _route = None
let config_of _config = None
let make_wiring root = { root; service = { Worktree.store=Worktree.store_create (); local=true; load_settings=(fun _ -> Error (Worktree.Operation {message=""; force_required=None})); on_updated=(fun _ -> ()) } }
let make ~data_dir ~resolve_project:_ ?config:_ () = make_wiring data_dir
let make_sqlite ~db:_ ~data_dir ~resolve_project:_ ?config:_ () = make_wiring data_dir
let create_location _wiring ~project:_ ~directory ?name:_ () = Ok { directory; root=directory }
let run_line root = root
let seed_root _wiring _project = ()
