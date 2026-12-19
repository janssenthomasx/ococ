(* GC and memory policy for low-spec machines (128-512 MB RAM).

   Two problems pull against each other on OCaml 4.14:
   - automatic compaction (max_overhead) is stop-the-world on
     whatever thread trips it; at 200 it ran on almost every major
     cycle once the live set shrank (35-60 ms every ~5 s idle, ~60
     per stream: stutter R1);
   - without compaction the major heap never shrinks: a startup
     catalog decode, a resize re-render or a large tool result
     leaves RSS at its high-water mark for the rest of the session.

   So automatic compaction is kept only as an emergency brake
   (heap more than 10x live), and the TUI compacts when the user is
   not looking: after [idle_after] seconds with no input, no draw
   and no turn running, when the heap has grown since the last
   compaction. A compaction pause the user cannot see is free.

   Low-memory mode (OPENCODE_LOW_MEM=1, or auto when MemTotal is
   under 1 GiB; OPENCODE_LOW_MEM=0 forces it off) compacts sooner,
   uses one malloc arena, defers the catalog refresh to idle, and
   lets other
   subsystems pick smaller caches and slower background polls
   through [low_mem ()]. *)

external malloc_tune : int -> int -> bool = "ocaml_opencode_malloc_tune"
external malloc_trim : unit -> bool = "ocaml_opencode_malloc_trim"

let mem_total_kb () =
  try
    let ic = open_in "/proc/meminfo" in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () ->
        let rec loop () =
          match input_line ic with
          | line ->
              if String.length line > 9 && String.sub line 0 9 = "MemTotal:"
              then
                Scanf.sscanf
                  (String.sub line 9 (String.length line - 9))
                  " %d" (fun kb -> Some kb)
              else loop ()
          | exception End_of_file -> None
        in
        loop ())
  with _ -> None

let low_mem_threshold_kb = 1024 * 1024

let low_mem =
  lazy
    (match Sys.getenv_opt "OPENCODE_LOW_MEM" with
    | Some ("1" | "true" | "yes" | "on") -> true
    | Some ("0" | "false" | "no" | "off") -> false
    | _ -> (
        match mem_total_kb () with
        | Some kb -> kb < low_mem_threshold_kb
        | None -> false))

let low_mem () = Lazy.force low_mem

let word_bytes = Sys.word_size / 8

(* compaction bookkeeping, main (TUI) thread only *)
let baseline_heap_words = ref 0
let last_compact_at = ref 0.
let compactions = ref 0
let requested = Atomic.make false

let configure () =
  let low = low_mem () in
  Gc.set
    {
      (Gc.get ()) with
      (* 40 (upstream 7e2dc3b, both modes): collect sooner than
         the 120 default *)
      Gc.space_overhead = 40;
      (* emergency brake only; idle compaction does the real work *)
      Gc.max_overhead = 1000;
    };
  (* own mmap per heap chunk (so a compaction really unmaps it);
     2 arenas instead of 8 x cores *)
  ignore (malloc_tune (128 * 1024) (if low then 1 else 2));
  baseline_heap_words := (Gc.quick_stat ()).Gc.heap_words

(* Ask the next idle window for a compaction (a background thread
   that just dropped a large structure, e.g. a replaced catalog,
   cannot compact itself without stalling the UI). *)
let request_compact () = Atomic.set requested true

let compact_now () =
  Gc.compact ();
  ignore (malloc_trim ());
  baseline_heap_words := (Gc.quick_stat ()).Gc.heap_words;
  last_compact_at := Unix.gettimeofday ();
  incr compactions;
  Atomic.set requested false

let idle_after () = if low_mem () then 1.5 else 3.0

(* Called from the TUI loop on a quiet tick. [idle_for] is the
   time since the last input event or frame. Compacts when the
   heap grew by a quarter (low-mem: an eighth) plus 4 MB over the
   post-compaction baseline, or when a compaction was requested;
   at most once every 10 s. *)
let idle_loop = Atomic.make false
let has_idle_loop () = Atomic.get idle_loop

(* when the current idle stretch began and when the TUI loop last
   reported it (quiet ticks come every ~0.5 s; activity stops them) *)
let idle_since = Atomic.make 0.
let idle_reported_at = Atomic.make 0.

let idle_tick ~idle_for =
  Atomic.set idle_loop true;
  let reported = Unix.gettimeofday () in
  Atomic.set idle_since (reported -. idle_for);
  Atomic.set idle_reported_at reported;
  if idle_for >= idle_after () then begin
    let now = Unix.gettimeofday () in
    if now -. !last_compact_at >= 10. then begin
      let heap = (Gc.quick_stat ()).Gc.heap_words in
      let base = !baseline_heap_words in
      let slack = (4 * 1024 * 1024) / word_bytes in
      let grown =
        heap > base + (base / if low_mem () then 8 else 4) + slack
      in
      if grown || Atomic.get requested then compact_now ()
    end
  end

(* For processes without a TUI loop (run/serve): compact right away
   if the heap is well past its baseline. *)
let compact_if_bloated () =
  let heap = (Gc.quick_stat ()).Gc.heap_words in
  let base = !baseline_heap_words in
  if heap > (2 * base) + ((8 * 1024 * 1024) / word_bytes) then compact_now ()

(* Run an allocation burst that is mostly short-lived (a catalog
   refresh: parse the models.dev body provider by provider, decode,
   prepare/merge copies) with a larger minor heap, so the parse
   trees die young instead of being promoted, and a lower
   space_overhead, so the major GC keeps pace instead of growing
   the heap; restore after and leave the heap to the idle
   compaction. Process-wide settings: other threads run under them
   for the duration too (more minor GCs' worth of CPU, not more
   memory). Nested or concurrent calls keep the first caller's
   saved settings. *)
let burst_depth = Atomic.make 0

let with_burst_gc f =
  if Atomic.fetch_and_add burst_depth 1 > 0 then
    Fun.protect ~finally:(fun () -> Atomic.decr burst_depth) f
  else begin
    let saved = Gc.get () in
    Gc.set
      {
        saved with
        Gc.minor_heap_size = max saved.Gc.minor_heap_size (1 lsl 20);
        space_overhead = min saved.Gc.space_overhead 40;
      };
    Fun.protect
      ~finally:(fun () ->
        let now = Gc.get () in
        Gc.set
          {
            now with
            Gc.minor_heap_size = saved.Gc.minor_heap_size;
            space_overhead = saved.Gc.space_overhead;
          };
        Atomic.decr burst_depth;
        request_compact ())
      f
  end


(* OPENCODE_DEBUG_TIMING=<file>: one line per traced step with the
   major heap size, for attributing a background burst (catalog
   refresh) to its steps. Off (one getenv) otherwise. *)
let trace_path = lazy (Sys.getenv_opt "OPENCODE_DEBUG_TIMING")

let trace label =
  match Lazy.force trace_path with
  | None -> ()
  | Some path -> (
      try
        let s = Gc.quick_stat () in
        let oc =
          open_out_gen [ Open_append; Open_creat; Open_text ] 0o644 path
        in
        Printf.fprintf oc "%.3f gc %s heap_mb=%.1f top_mb=%.1f\n"
          (Unix.gettimeofday ()) label
          (float_of_int (s.Gc.heap_words * word_bytes) /. 1048576.)
          (float_of_int (s.Gc.top_heap_words * word_bytes) /. 1048576.);
        close_out oc
      with _ -> ())

(* Finish the current major cycle and one more (blocks allocated
   while marking survive the cycle they were born in) in small
   slices, yielding between them so other threads (the TUI) keep
   the runtime lock most of the time. For a background burst that
   just turned a large transient (the fetched response chunks)
   into garbage: the next phase (catalog decode) then reuses those
   pages instead of growing the heap past them. *)
let reclaim_gently () =
  let start = (Gc.quick_stat ()).Gc.major_collections in
  let rec loop n =
    if n > 0 && (Gc.quick_stat ()).Gc.major_collections < start + 2 then begin
      ignore (Gc.major_slice 0);
      Thread.yield ();
      loop (n - 1)
    end
  in
  loop 400

(* Seconds the TUI has been idle (no input, no frames, no turn), 0
   while it is busy or when no TUI loop reports. *)
let idle_for_now () =
  let now = Unix.gettimeofday () in
  if now -. Atomic.get idle_reported_at > 2.0 then 0.
  else now -. Atomic.get idle_since

(* Low-memory mode: hold a background burst (catalog refresh) until
   the TUI has been idle [min_idle] seconds, so its transient peak
   does not stack on a turn's (large tool result, long render) and
   its CPU does not land on typing. Gives up waiting after
   [max_wait] seconds. No-op outside low-memory mode or without a
   TUI loop. *)
let wait_for_idle ?(min_idle = 5.0) ?(max_wait = 600.0) () =
  if low_mem () && has_idle_loop () then begin
    let deadline = Unix.gettimeofday () +. max_wait in
    while idle_for_now () < min_idle && Unix.gettimeofday () < deadline do
      Thread.delay 1.0
    done
  end

(* Upstream 7e2dc3b compacts once the heap is past a threshold
   after the catalog load and 10 s into the session. With a TUI
   loop running, that stop-the-world pause would land wherever the
   background thread happens to be (typing, first frame), so it is
   handed to the idle window instead; without a TUI (run/serve,
   tests) it compacts right away as upstream does. *)
let compact_if_heap_over ~mb =
  let s = Gc.quick_stat () in
  if s.Gc.heap_words * word_bytes > mb * 1024 * 1024 then
    if has_idle_loop () then request_compact () else compact_now ()
