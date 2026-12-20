type parent_filter = Root | All
type t = { rows : (Session.t * Session.t option) list }
let list store ?parent:_ ~limit:_ () = List.map fst store.rows
let get store id =
  match List.find_opt (fun (s, _) -> s.Session.id = id) store.rows with
  | Some (s, _) -> Some s
  | None -> None
let load_uncached store id =
  match List.find_opt (fun (s, _) -> s.Session.id = id) store.rows with
  | Some (_, loaded) -> loaded
  | None -> None
