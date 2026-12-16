(* SharedCache (core/src/shared-cache.ts): one load per key, joined
   by concurrent callers; a result stays fresh for the caller's
   interval (10 minutes by default), transient failures retry 3
   times with exponential backoff, a failure the caller keeps
   preserves the last good value, and entries unread for 24 hours
   (or two of their intervals, if longer) are dropped. Interrupts
   and defects are never kept. The clock is injected so tests run
   on virtual time; loads run on their own thread so callers can
   join, or abandon the join, without stopping the load. *)

type clock = { now_ms : unit -> int; sleep_ms : int -> unit }

let real_clock =
  {
    now_ms = (fun () -> int_of_float (Unix.gettimeofday () *. 1000.));
    sleep_ms = (fun ms -> Thread.delay (float_of_int ms /. 1000.));
  }

module Virtual_clock = struct
  type t = { mutable now : int; mutex : Mutex.t; cond : Condition.t }

  let make () = { now = 0; mutex = Mutex.create (); cond = Condition.create () }

  let now_ms t =
    Mutex.lock t.mutex;
    let now = t.now in
    Mutex.unlock t.mutex;
    now

  let advance t ms =
    Mutex.lock t.mutex;
    t.now <- t.now + ms;
    Condition.broadcast t.cond;
    Mutex.unlock t.mutex

  let sleep_ms t ms =
    Mutex.lock t.mutex;
    let deadline = t.now + ms in
    while t.now < deadline do
      Condition.wait t.cond t.mutex
    done;
    Mutex.unlock t.mutex

  let clock t = { now_ms = (fun () -> now_ms t); sleep_ms = sleep_ms t }
end

(* How long a result stays fresh unless a caller passes its own. *)
let interval_ms = 10 * 60 * 1000

let unread_ms = 24 * 60 * 60 * 1000

(* A short, one-way stand-in for a secret in a cache key. *)
let fingerprint secret =
  String.sub (Provider_bedrock.sha256_hex secret) 0 16

(* The failure shapes SharedCache.transient counts: network errors,
   timeouts and HTTP 408, 429, 500, 502, 503 or 504. Anything else
   (a bare status number, a message, an invalid URL) is not
   transient, matching the original's HttpClientError check. *)
type failure =
  | Transport
  | Timeout
  | Status of int
  | Invalid_url
  | Message of string
  | Number of int

let transient = function
  | Transport | Timeout -> true
  | Status code -> List.mem code [ 408; 429; 500; 502; 503; 504 ]
  | Invalid_url | Message _ | Number _ -> false

type ('a, 'e) exit =
  | Success of 'a
  | Failure of 'e
  | Die of string
  | Interrupt

type ('a, 'e) handle = {
  mutable result : ('a, 'e) exit option;
  cond : Condition.t;
}

type entry = {
  mutable last : (Obj.t * int) option; (* exit, delivery time *)
  mutable loading : Obj.t option; (* handle *)
  mutable read : int;
  mutable unread : int;
}

type t = {
  clock : clock;
  entries : (string, entry) Hashtbl.t;
  mutex : Mutex.t;
}

let make clock = { clock; entries = Hashtbl.create 16; mutex = Mutex.create () }

let with_lock cache run =
  Mutex.lock cache.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock cache.mutex) run

let poll handle = handle.result

let join cache handle =
  with_lock cache (fun () ->
      while handle.result = None do
        Condition.wait handle.cond cache.mutex
      done;
      Option.get handle.result)

let get_async cache ~key ?(interval_ms = interval_ms) ?(force = false)
    ?(keep = fun _ -> true) ?(transient = fun _ -> false) ~load () =
  with_lock cache (fun () ->
      let now = cache.clock.now_ms () in
      (* Drop entries nobody asked for within their unread window,
         never one still loading. *)
      let dropped =
        Hashtbl.fold
          (fun key item acc ->
            if item.loading = None && now - item.read > item.unread then
              key :: acc
            else acc)
          cache.entries []
      in
      List.iter (Hashtbl.remove cache.entries) dropped;
      let entry =
        match Hashtbl.find_opt cache.entries key with
        | Some entry -> entry
        | None ->
            let entry =
              { last = None; loading = None; read = now; unread = unread_ms }
            in
            Hashtbl.replace cache.entries key entry;
            entry
      in
      entry.read <- now;
      (* A caller refreshing less often than daily must never find
         its entry dropped between two of its refreshes. *)
      entry.unread <- max entry.unread (2 * interval_ms);
      match entry.last with
      | Some (exit, time) when (not force) && now - time < interval_ms ->
          { result = Some (Obj.obj exit); cond = Condition.create () }
      | _ -> (
          match entry.loading with
          | Some handle -> Obj.obj handle
          | None ->
              let handle = { result = None; cond = Condition.create () } in
              entry.loading <- Some (Obj.repr handle);
              let _thread =
                Thread.create
                  (fun () ->
                    let rec attempt retries =
                      match load () with
                      | Failure error when transient error && retries < 3 ->
                          cache.clock.sleep_ms (1000 lsl retries);
                          attempt (retries + 1)
                      | exit -> exit
                    in
                    let exit = attempt 0 in
                    with_lock cache (fun () ->
                        let time = cache.clock.now_ms () in
                        entry.read <- time;
                        let delivered =
                          match exit with
                          | Interrupt | Die _ -> exit
                          | Success _ ->
                              entry.last <- Some (Obj.repr exit, time);
                              exit
                          | Failure error ->
                              let kept =
                                match entry.last with
                                | Some (previous, _)
                                  when (match Obj.obj previous with
                                        | Success _ -> true
                                        | _ -> false)
                                       && keep error ->
                                    Some previous
                                | _ -> None
                              in
                              let stored =
                                match kept with
                                | Some previous -> previous
                                | None -> Obj.repr exit
                              in
                              entry.last <- Some (stored, time);
                              Obj.obj stored
                        in
                        entry.loading <- None;
                        handle.result <- Some delivered;
                        Condition.broadcast handle.cond))
                  ()
              in
              handle))

let get cache ~key ?interval_ms ?force ?keep ?transient ~load () =
  join cache
    (get_async cache ~key ?interval_ms ?force ?keep ?transient ~load ())
