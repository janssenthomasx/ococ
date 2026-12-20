(* Stub for lib/tui_dialog.ml: the descriptor face the SLA port
   implements (dialog id + lines, clamped slice/pad). *)

type state = { id : string; lines : string list }

type leader_state = Idle | Leader_pending of float

let render_lines ?color ~width ~height state =
  ignore color;
  let width, height = Tui_util.clamp_terminal_size width height in
  let head =
    "DIALOG id=" ^ state.id ^ " w=" ^ string_of_int width ^ " h="
    ^ string_of_int height
  in
  let rec take n = function
    | [] -> []
    | _ when n <= 0 -> []
    | x :: rest -> x :: take (n - 1) rest
  in
  let out = head :: take (max 0 (height - 1)) state.lines in
  out @ List.init (max 0 (height - List.length out)) (fun _ -> Tui.pad width "")
