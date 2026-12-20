type error = { operation : string; message : string }

type t = {
  capture_queue : string option list ref;
  diff_queue : (Tool_edit.file_diff list, error) result list ref;
  restore_log : string list ref;
  diff_log : string list ref;
}

let create () =
  {
    capture_queue = ref [];
    diff_queue = ref [];
    restore_log = ref [];
    diff_log = ref [];
  }

let capture t =
  match !(t.capture_queue) with
  | [] -> None
  | value :: rest ->
      t.capture_queue := rest;
      value

let restore t files =
  let rendered =
    List.map (fun (file, tree) -> file ^ "=" ^ tree) files
    |> String.concat " "
  in
  t.restore_log :=
    !(t.restore_log)
    @ [ if rendered = "" then "restore" else "restore " ^ rendered ];
  Ok ()

let diff t ~from ~to_ ?context:_ ?paths () =
  let paths = Option.value paths ~default:[] in
  t.diff_log :=
    !(t.diff_log)
    @ [
        Printf.sprintf "diff from=%s to=%s paths=[%s]" from to_
          (String.concat "," paths);
      ];
  if paths = [] then Ok []
  else
    match !(t.diff_queue) with
    | [] -> Error { operation = "diff"; message = "empty diff queue" }
    | result :: rest ->
        t.diff_queue := rest;
        result
