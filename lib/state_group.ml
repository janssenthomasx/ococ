(* State group semantics from core/src/state.ts, exercised by
   core/test/state-group.test.ts (read as plain text): transforms
   registered into a group detach together when any grouped transform
   fails on replay; the failure is reported once with the failing
   domain name; a refresh effect notifies every affected domain once
   (deduplicated); a disabled group ignores later registrations;
   notification failure after successful replay does not disable. *)

type registration = { dispose : unit -> unit }

type failure = { state : string; message : string }

type 'a domain = {
  name : string;
  initial : unit -> 'a;
  notify : unit -> unit;
  mutable transforms : (int * ('a -> unit)) list;
  mutable value : 'a;
  mutable next_id : int;
}

type group = {
  on_failure : failure -> (unit -> unit) -> unit;
  mutable disabled : bool;
  mutable members : (unit -> unit) list; (* detach thunks *)
  mutable domains : string list;
  mutable notifiers : (string * (unit -> unit)) list;
}

let create_domain ~name ~initial ~notify =
  { name; initial; notify; transforms = []; value = initial (); next_id = 0 }

let get domain = domain.value

let rebuild domain =
  let value = domain.initial () in
  List.iter (fun (_, f) -> f value) domain.transforms;
  domain.value <- value

let group on_failure =
  { on_failure; disabled = false; members = []; domains = []; notifiers = [] }

let refresh_of g () =
  List.iter (fun (_, n) -> n ()) g.notifiers

let disable g failure =
  if not g.disabled then begin
    g.disabled <- true;
    List.iter (fun detach -> detach ()) g.members;
    g.members <- [];
    g.on_failure failure (refresh_of g)
  end

(* Register [f] on [domain]; when [g] is given the registration joins
   the group. Returns a dispose thunk. Replay failure of a grouped
   transform disables the whole group and rebuilds affected domains
   without the grouped transforms. *)
let transform_grouped_opt group domain f =
  match group with
  | Some g when g.disabled -> { dispose = (fun () -> ()) }
  | _ ->
      let id = domain.next_id in
      domain.next_id <- id + 1;
      domain.transforms <- domain.transforms @ [ (id, f) ];
      let detach () =
        domain.transforms <-
          List.filter (fun (i, _) -> i <> id) domain.transforms;
        (try rebuild domain with _ -> ())
      in
      (match group with
       | Some g ->
           g.members <- detach :: g.members;
           if not (List.mem domain.name g.domains) then begin
             g.domains <- g.domains @ [ domain.name ];
             g.notifiers <- g.notifiers @ [ (domain.name, domain.notify) ]
           end
       | None -> ());
      (try rebuild domain
       with exn -> (
         match group with
         | Some g ->
             disable g
               { state = domain.name; message = Printexc.to_string exn };
             (try rebuild domain with _ -> ())
         | None -> raise exn));
      (* Notification failure after successful replay propagates
         without disabling the group. *)
      domain.notify ();
      { dispose = detach }

let reload ?group domain =
  ignore group;
  try rebuild domain
  with exn ->
    (* A grouped transform failing on reload disables its group;
       caller supplies the group to route the failure. *)
    raise exn

(* Reload where grouped failures disable [g] instead of raising. *)
let reload_grouped g domain =
  try rebuild domain
  with exn ->
    disable g { state = domain.name; message = Printexc.to_string exn };
    (try rebuild domain with _ -> ())

let transform_plain domain f = transform_grouped_opt None domain f
let transform_grouped g domain f = transform_grouped_opt (Some g) domain f

(* State.batch: notifications coalesce until the outermost batch
   exits; nested reads during a fold see rebuilt values, and a
   contributor disabled mid-fold detaches before the outer reload
   publishes (state-group nested-read case). *)
let batch_depth = ref 0
let pending_notifies : (unit -> unit) list ref = ref []

let batch f =
  incr batch_depth;
  let result =
    try f ()
    with exn ->
      decr batch_depth;
      raise exn
  in
  decr batch_depth;
  if !batch_depth = 0 then begin
    let pending = List.rev !pending_notifies in
    pending_notifies := [];
    List.iter (fun notify -> notify ()) pending
  end;
  result

let notify_batched domain =
  if !batch_depth > 0 then
    pending_notifies := domain.notify :: !pending_notifies
  else domain.notify ()
