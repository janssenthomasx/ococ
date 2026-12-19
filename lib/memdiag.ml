(* Memory diagnostics, off unless an environment variable asks for it.

   OPENCODE_MEMSTAT=<file>   append one line of Gc.quick_stat every
                             second (heap/top-heap words, collections,
                             compactions); OPENCODE_MEMSTAT_FULL=1 uses
                             Gc.stat (adds live words, walks the heap).
   OPENCODE_MEMPROF=<file>   statistical memory profiler (Gc.Memprof,
                             sampling rate OPENCODE_MEMPROF_RATE,
                             default 1e-4): every 5 s rewrite <file>
                             with the live sampled major-heap bytes
                             grouped by allocation site (innermost
                             frames from this project).

   Both run in one background thread that only wakes once a second,
   so with neither variable set nothing is started. *)

let words_mb w = float_of_int (w * (Sys.word_size / 8)) /. 1048576.

(* live sampled blocks: id -> (samples, site); each sample stands
   for 1/rate words *)
let live : (int, int * string) Hashtbl.t = Hashtbl.create 4096
let live_lock = Mutex.create ()
let next_id = ref 0

(* The dump thread allocates while it holds [live_lock]; a sampled
   allocation (or a dealloc callback run by its own GC work) would
   re-enter the tracker on that thread and self-deadlock, after
   which every other thread blocks on its next sample (the TUI
   froze). Callbacks on the dumping thread are dropped instead. *)
let dumping_thread = Atomic.make (-1)
let on_dumper () = Atomic.get dumping_thread = Thread.id (Thread.self ())

let site_of_callstack (cs : Printexc.raw_backtrace) : string =
  let slots =
    match Printexc.backtrace_slots cs with Some s -> s | None -> [||]
  in
  let frames = ref [] in
  (* project frames carry their directory (lib/cli.ml); stdlib
     frames (list.ml, buffer.ml) do not *)
  let skip_runtime (loc : Printexc.location) =
    not (String.contains loc.Printexc.filename '/')
  in
  Array.iter
    (fun slot ->
      if List.length !frames < 4 then
        match Printexc.Slot.location slot with
        | Some loc when not (skip_runtime loc) ->
            frames :=
              Printf.sprintf "%s:%d" loc.Printexc.filename
                loc.Printexc.line_number
              :: !frames
        | _ -> ())
    slots;
  match List.rev !frames with
  | [] -> "?"
  | fs -> String.concat " < " fs

(* minor allocations that survive are what we want too: track them
   through promotion. *)
let start_memprof_full rate =
  ignore (Printexc.record_backtrace true);
  let track (info : Gc.Memprof.allocation) =
    if on_dumper () then None else
    let words = info.Gc.Memprof.n_samples in
    let site = site_of_callstack info.Gc.Memprof.callstack in
    Mutex.lock live_lock;
    incr next_id;
    let id = !next_id in
    Hashtbl.replace live id (words, site);
    Mutex.unlock live_lock;
    Some id
  in
  let untrack id =
    if not (on_dumper ()) then begin
      Mutex.lock live_lock;
      Hashtbl.remove live id;
      Mutex.unlock live_lock
    end
  in
  Gc.Memprof.start ~sampling_rate:rate ~callstack_size:24
    {
      Gc.Memprof.alloc_minor = track;
      alloc_major = track;
      promote = (fun id -> Some id);
      dealloc_minor = untrack;
      dealloc_major = untrack;
    }

let dump_memprof file rate =
  let by_site = Hashtbl.create 256 in
  Atomic.set dumping_thread (Thread.id (Thread.self ()));
  Mutex.lock live_lock;
  Fun.protect
    ~finally:(fun () ->
      Mutex.unlock live_lock;
      Atomic.set dumping_thread (-1))
    (fun () ->
      Hashtbl.iter
        (fun _ (w, site) ->
          let prev = try Hashtbl.find by_site site with Not_found -> 0 in
          Hashtbl.replace by_site site (prev + w))
        live);
  let rows = Hashtbl.fold (fun s w acc -> (w, s) :: acc) by_site [] in
  let rows = List.sort (fun (a, _) (b, _) -> compare b a) rows in
  let total = List.fold_left (fun acc (w, _) -> acc + w) 0 rows in
  (* each sample stands for 1/rate words *)
  let est w = words_mb (int_of_float (float_of_int w /. rate)) in
  let tmp = file ^ ".tmp" in
  let oc = open_out tmp in
  Printf.fprintf oc "# t=%.1f est_live_MB=%.1f heap_MB=%.1f\n"
    (Unix.gettimeofday ()) (est total)
    (words_mb (Gc.quick_stat ()).Gc.heap_words);
  List.iteri
    (fun i (w, s) ->
      if i < 60 then Printf.fprintf oc "%8.2f MB  %s\n" (est w) s)
    rows;
  close_out oc;
  Sys.rename tmp file

let start () =
  let memstat = Sys.getenv_opt "OPENCODE_MEMSTAT" in
  let memprof = Sys.getenv_opt "OPENCODE_MEMPROF" in
  if memstat = None && memprof = None then ()
  else begin
    let rate =
      match Sys.getenv_opt "OPENCODE_MEMPROF_RATE" with
      | Some r -> (try float_of_string r with _ -> 1e-4)
      | None -> 1e-4
    in
    (match memprof with
    | Some _ ->
        start_memprof_full rate
    | None -> ());
    let full = Sys.getenv_opt "OPENCODE_MEMSTAT_FULL" = Some "1" in
    let t0 = Unix.gettimeofday () in
    ignore
      (Thread.create
         (fun () ->
           let n = ref 0 in
           while true do
             Thread.delay 1.0;
             incr n;
             (match memstat with
             | Some f -> (
                 try
                   let s = if full then Gc.stat () else Gc.quick_stat () in
                   let oc =
                     open_out_gen [ Open_append; Open_creat ] 0o644 f
                   in
                   Printf.fprintf oc
                     "t=%.1f heap_mb=%.1f top_mb=%.1f live_mb=%.1f \
                      free_mb=%.1f minor_mw=%.0f major_mw=%.0f minors=%d \
                      majors=%d compactions=%d chunks=%d\n"
                     (Unix.gettimeofday () -. t0)
                     (words_mb s.Gc.heap_words)
                     (words_mb s.Gc.top_heap_words)
                     (words_mb s.Gc.live_words) (words_mb s.Gc.free_words)
                     (s.Gc.minor_words /. 1e6) (s.Gc.major_words /. 1e6)
                     s.Gc.minor_collections s.Gc.major_collections
                     s.Gc.compactions s.Gc.heap_chunks;
                   close_out oc
                 with _ -> ())
             | None -> ());
             match memprof with
             | Some f when !n mod 5 = 0 -> (
                 try dump_memprof f rate with _ -> ())
             | _ -> ()
           done)
         ())
  end
