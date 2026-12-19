(* Verbatim extract of lib/plugin_transform.ml lines 573-806
   (module State) for the location_watcher_policy differential
   oracle. The domain registries over State are later slices. *)

module State = struct
  type failure = { state : string; cause : exn }

  type group = {
    mutable failed : bool;
    mutable registrations : grouped_registration list;
    report : failure -> (unit -> unit) -> unit;
  }

  and grouped_registration = {
    remove : unit -> bool;
    notify : unit -> unit;
    (* The owning State, for per-domain notification dedupe: each
       registration has its own notify closure. *)
    owner : Obj.t;
  }

  let group report = { failed = false; registrations = []; report }

  let group_failed group = group.failed

  let disable group failure =
    if not group.failed then begin
      group.failed <- true;
      let notifications = ref [] in
      List.iter
        (fun registration ->
          ignore (registration.remove ());
          if
            not
              (List.exists
                 (fun (owner, _) -> owner == registration.owner)
                 !notifications)
          then
            notifications :=
              (registration.owner, registration.notify) :: !notifications)
        group.registrations;
      group.report failure (fun () ->
          List.iter (fun (_, notify) -> notify ()) (List.rev !notifications))
    end

  type batch = {
    mutable active : bool;
    shutdown : bool;
    mutable notifications : (unit -> unit) list;
  }

  let current_batch : batch option ref = ref None
  let current_group : group option ref = ref None

  let with_group group run =
    let previous = !current_group in
    current_group := Some group;
    Fun.protect ~finally:(fun () -> current_group := previous) run

  let run_batch shutdown run =
    match !current_batch with
    | Some batch when batch.active && not shutdown -> run ()
    | _ ->
        let batch = { active = true; shutdown; notifications = [] } in
        let previous = !current_batch in
        current_batch := Some batch;
        let exit =
          Fun.protect
            ~finally:(fun () -> current_batch := previous)
            (fun () ->
              match run () with
              | value -> Ok value
              | exception cause -> Error cause)
        in
        batch.active <- false;
        let first_error = ref None in
        List.iter
          (fun notify ->
            match notify () with
            | () -> ()
            | exception cause ->
                if !first_error = None then first_error := Some cause)
          (List.rev batch.notifications);
        (match (exit, !first_error) with
        | Error cause, _ -> raise cause
        | Ok _, Some cause -> raise cause
        | Ok value, None -> value)

  let batch run = run_batch false run
  let shutdown run = run_batch true run

  (* State.changes: notify only when the serialized projection
     differs from the last notified value; first always runs. *)
  let changes project notify =
    let published = ref None in
    fun state ->
      let next = Json.to_string (project state) in
      if !published <> Some next then begin
        published := Some next;
        notify state
      end

  type ('state, 'editor) t = {
    name : string;
    initial : unit -> 'state;
    editor : 'state -> 'editor;
    notify_state : ('state -> unit) option;
    mutable value : 'state;
    mutable transforms : transform list;
    mutable dirty : bool;
    mutable closed : bool;
    mutable version : int;
    mutable notify_thunk : (unit -> unit) option;
  }

  and transform = {
    run : Obj.t -> unit;
    transform_group : group option;
  }

  let create ?(name = "anonymous") ~initial ~editor ?notify () =
    {
      name;
      initial;
      editor;
      notify_state = notify;
      value = initial ();
      transforms = [];
      dirty = false;
      closed = false;
      version = 0;
      notify_thunk = None;
    }

  let invalidate state =
    state.dirty <- true;
    state.version <- state.version + 1

  let revision state = state.version

  let rec get state =
    if state.closed || not state.dirty then state.value
    else begin
      let started = state.version in
      let next = state.initial () in
      let editor = state.editor next in
      let rec apply = function
        | [] -> ()
        | transform :: rest ->
            (match transform.run (Obj.repr editor) with
            | () -> ()
            | exception cause -> (
                match transform.transform_group with
                | None -> raise cause
                | Some group ->
                    disable group { state = state.name; cause }));
            if state.version = started then apply rest
      in
      apply state.transforms;
      if state.version <> started then get state
      else begin
        state.value <- next;
        state.dirty <- false;
        state.value
      end
    end

  (* One stable notify thunk per State, so a batch holds it once. *)
  let notify_thunk state =
    match state.notify_thunk with
    | Some thunk -> thunk
    | None ->
        let thunk =
          match state.notify_state with
          | None -> fun () -> ()
          | Some notify -> fun () -> if not state.closed then notify (get state)
        in
        state.notify_thunk <- Some thunk;
        thunk

  let changed state =
    if not state.closed then begin
      invalidate state;
      match !current_batch with
      | Some batch when batch.active ->
          if batch.shutdown then state.closed <- true
          else begin
            let notify = notify_thunk state in
            if not (List.exists (fun n -> n == notify) batch.notifications)
            then batch.notifications <- notify :: batch.notifications
          end
      | _ -> notify_thunk state ()
    end

  let transform state update =
    let group = !current_group in
    match group with
    | Some group when group.failed -> fun () -> ()
    | _ ->
        let entry =
          {
            run = (fun editor -> update (Obj.obj editor));
            transform_group = group;
          }
        in
        let registration_ref = ref None in
        let registration =
          {
            remove =
              (fun () ->
                if List.exists (fun t -> t == entry) state.transforms then begin
                  state.transforms <-
                    List.filter (fun t -> t != entry) state.transforms;
                  (match group with
                  | Some group ->
                      group.registrations <-
                        List.filter
                          (fun r -> Some r != !registration_ref)
                          group.registrations
                  | None -> ());
                  invalidate state;
                  true
                end
                else false);
            notify = (fun () -> changed state);
            owner = Obj.repr state;
          }
        in
        registration_ref := Some registration;
        state.transforms <- state.transforms @ [ entry ];
        (match group with
        | Some group -> group.registrations <- registration :: group.registrations
        | None -> ());
        changed state;
        fun () -> if registration.remove () then changed state

  let reload state = changed state
end
