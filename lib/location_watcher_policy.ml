(* LocationWatcherPolicy (core/src/filesystem/
   location-watcher-policy.ts, read as plain text), over
   Plugin_transform.State: transforms add ignore patterns, observers
   are notified with the current policy read per listener -- a
   reentrant transform inside an earlier listener reaches later
   ones with the latest value. Batched registrations/disposals are
   read before notifying (State.batch). *)

type editor = { add : string list -> unit; list : unit -> string list }

type t = {
  state : (string list ref, editor) Plugin_transform.State.t;
  listeners : (string list -> unit) list ref;
}

let current policy = !(Plugin_transform.State.get policy.state)

let create () =
  let listeners = ref [] in
  let self = ref None in
  let state =
    Plugin_transform.State.create ~name:"location-watcher-policy"
      ~initial:(fun () -> ref [])
      ~editor:(fun ignore ->
        {
          add = (fun patterns -> ignore := !ignore @ patterns);
          list = (fun () -> !ignore);
        })
      ~notify:(fun _ ->
        (* Read per listener, as the original notify does. *)
        match !self with
        | None -> ()
        | Some policy ->
            List.iter
              (fun listener -> listener (current policy))
              !listeners)
      ()
  in
  let policy = { state; listeners } in
  self := Some policy;
  policy

let transform policy update =
  Plugin_transform.State.transform policy.state update

let reload policy = Plugin_transform.State.reload policy.state

(* observe returns its dispose, the Scope finalizer of the
   original. *)
let observe policy listener =
  let active = ref true in
  policy.listeners := !(policy.listeners) @ [ listener ];
  fun () ->
    if !active then begin
      active := false;
      policy.listeners :=
        List.filter (fun other -> other != listener) !(policy.listeners)
    end
