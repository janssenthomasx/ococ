(* Stub of lib/tui_screens.ml: toast types and toast_show,
   verbatim from the original. *)

type toast_variant = Toast_info | Toast_success | Toast_warning | Toast_error

type toast = {
  toast_title : string option;
  message : string;
  variant : toast_variant;
  duration_ms : int;
  action_label : string option;
}

let toast_make ?title ?(duration_ms = 5000) ?action_label ~variant message =
  { toast_title = title; message; variant; duration_ms; action_label }

type toast_queue = {
  current : toast option;
  queue : toast list;
  paused : bool;
  remaining_ms : int;
  started_at_ms : float;
}

let toast_empty =
  { current = None; queue = []; paused = false; remaining_ms = 0; started_at_ms = 0.0 }

let toast_show ~now_ms state toast =
  let same (a : toast) (b : toast) =
    a.toast_title = b.toast_title && a.message = b.message
    && a.variant = b.variant
    && a.action_label = b.action_label
  in
  match state.current with
  | Some current when same current toast ->
      {
        state with
        current = Some toast;
        queue =
          List.filter (fun queued -> not (same queued toast)) state.queue;
        remaining_ms = toast.duration_ms;
        started_at_ms = now_ms;
      }
  | Some _ when List.exists (same toast) state.queue -> state
  | Some _ when state.paused || state.queue <> [] ->
      { state with queue = state.queue @ [ toast ] }
  | _ ->
      {
        current = Some toast;
        queue = state.queue;
        paused = state.paused;
        remaining_ms = toast.duration_ms;
        started_at_ms = now_ms;
      }
