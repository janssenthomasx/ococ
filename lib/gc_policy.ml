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
external trim_file_text : unit -> int = "ocaml_opencode_trim_file_text"
external trim_file_data : unit -> int = "ocaml_opencode_trim_file_data"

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

(* Memory tier: the budget (MB) the whole session -- TUI plus every
   child process -- should fit in. Chosen, first match wins, by
   - `occ --mem <MB>` (bin/main.ml turns it into OPENCODE_MEM, so
     children and the pty daemon see the same tier);
   - OPENCODE_MEM=<MB>;
   - OPENCODE_LOW_MEM (alias kept from the first low-memory round):
     1/true/yes/on = 128, 2 = 64, 0/false/no/off = no budget;
   - MemTotal: < 128 MiB -> 32, < 256 MiB -> 64, < 1 GiB -> 128.
   No budget (None) is the normal full-size behaviour. *)
type tier = Full | T128 | T64 | T32 | T16

let parse_mb s =
  let s = String.trim (String.lowercase_ascii s) in
  let s =
    if String.length s > 1 && (s.[String.length s - 1] = 'm') then
      String.sub s 0 (String.length s - 1)
    else s
  in
  match int_of_string_opt s with Some mb when mb > 0 -> Some mb | _ -> None

(* --mem from argv directly: module initialisers (cache sizes in
   Tui_message, ...) can force the tier before bin/main.ml has
   stripped the flag and exported it *)
let argv_mem () =
  let n = Array.length Sys.argv in
  let rec go i =
    if i >= n then None
    else
      let a = Sys.argv.(i) in
      if a = "--" then None
      else if a = "--mem" && i + 1 < n then parse_mb Sys.argv.(i + 1)
      else if String.length a > 6 && String.sub a 0 6 = "--mem=" then
        parse_mb (String.sub a 6 (String.length a - 6))
      else go (i + 1)
  in
  go 1

let budget =
  lazy
    (match
       match argv_mem () with
       | Some _ as m -> m
       | None -> Option.bind (Sys.getenv_opt "OPENCODE_MEM") parse_mb
     with
     | Some mb -> Some mb
     | None -> (
         match Sys.getenv_opt "OPENCODE_LOW_MEM" with
         | Some ("1" | "true" | "yes" | "on") -> Some 128
         | Some "2" -> Some 64
         | Some ("0" | "false" | "no" | "off") -> None
         | _ -> (
             match mem_total_kb () with
             | Some kb when kb < 128 * 1024 -> Some 32
             | Some kb when kb < 256 * 1024 -> Some 64
             | Some kb when kb < low_mem_threshold_kb -> Some 128
             | _ -> None)))

let budget_mb () = Lazy.force budget

let tier () =
  match budget_mb () with
  | None -> Full
  | Some mb when mb >= 1024 -> Full
  | Some mb when mb >= 96 -> T128
  | Some mb when mb >= 48 -> T64
  | Some mb when mb >= 24 -> T32
  | Some _ -> T16

let tier_name () =
  match tier () with
  | Full -> "full" | T128 -> "128" | T64 -> "64" | T32 -> "32" | T16 -> "16"

(* pick a size by tier; 16 uses the 32 value unless given *)
let by_tier ~full ~t128 ~t64 ~t32 ?(t16 = t32) () =
  match tier () with
  | Full -> full | T128 -> t128 | T64 -> t64 | T32 -> t32 | T16 -> t16

let low_mem () = tier () <> Full

(* 64 MB and below: background work that is only nice to have
   (models.dev refresh, discovery polls) is off unless asked for *)
let tight () = match tier () with T64 | T32 | T16 -> true | _ -> false

(* 32 MB and below: minimal UI (no sidebar, no animations) *)
let minimal_ui () = match tier () with T32 | T16 -> true | _ -> false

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
      Gc.space_overhead = by_tier ~full:40 ~t128:40 ~t64:30 ~t32:12 ();
      (* emergency brake only; idle compaction does the real work *)
      Gc.max_overhead = 1000;
      (* minor heap: 256k words (2 MB) by default; 1 MB at 64,
         256 KB at 32 and below *)
      Gc.minor_heap_size =
        by_tier ~full:(Gc.get ()).Gc.minor_heap_size
          ~t128:(Gc.get ()).Gc.minor_heap_size ~t64:(128 * 1024)
          ~t32:(32 * 1024) ();
    };
  (* own mmap per heap chunk (so a compaction really unmaps it);
     2 arenas instead of 8 x cores *)
  ignore (malloc_tune (128 * 1024) (if low then 1 else 2));
  (* module initialisation faulted in ~18 MB of the binary's text
     (fault-around/readahead over 277 modules' init code); at 64
     and below hand the clean pages back right away *)
  if tight () then begin
    ignore (trim_file_text ());
    ignore (trim_file_data ())
  end;
  baseline_heap_words := (Gc.quick_stat ()).Gc.heap_words

(* Ask the next idle window for a compaction (a background thread
   that just dropped a large structure, e.g. a replaced catalog,
   cannot compact itself without stalling the UI). *)
let request_compact () = Atomic.set requested true

(* OPENCODE_DEBUG_TIMING: one line per idle compaction (when, how
   long, heap after) *)
let trace_compact t0 =
  match Sys.getenv_opt "OPENCODE_DEBUG_TIMING" with
  | None -> ()
  | Some path -> (
      try
        let oc =
          open_out_gen [ Open_append; Open_creat; Open_text ] 0o644 path
        in
        Printf.fprintf oc "%.3f compact %.1fms heap_mb=%.1f\n" t0
          ((Unix.gettimeofday () -. t0) *. 1000.)
          (float_of_int ((Gc.quick_stat ()).Gc.heap_words * (Sys.word_size / 8))
           /. 1048576.);
        close_out oc
      with _ -> ())

let compact_now () =
  let t0 = Unix.gettimeofday () in
  Gc.compact ();
  ignore (malloc_trim ());
  (* --mem tiers: also let go of the clean file pages (binary text,
     PIE relocation table) that were touched once and are not part
     of the working set; see mem_stubs.c *)
  if low_mem () then begin
    ignore (trim_file_text ());
    (* and the binary's data pages that are still clean file
       pages (non-PIE: ~9 MB of static OCaml data, 2-3 MB of it
       read in a turn) *)
    if tight () then ignore (trim_file_data ())
  end;
  baseline_heap_words := (Gc.quick_stat ()).Gc.heap_words;
  last_compact_at := Unix.gettimeofday ();
  incr compactions;
  Atomic.set requested false;
  trace_compact t0

let idle_after () = by_tier ~full:3.0 ~t128:1.5 ~t64:1.0 ~t32:1.0 ()

(* minimum seconds between two idle compactions *)
let compact_every () = by_tier ~full:10. ~t128:10. ~t64:5. ~t32:8. ()

(* idle-compaction growth trigger: heap over baseline by
   1/[growth_div] + [slack_mb] *)
let growth_div () = by_tier ~full:4 ~t128:8 ~t64:16 ~t32:16 ()

(* 32 tier: 2 MB slack and 8 s between idle compactions (was 1 MB /
   4 s): right after a compaction the heap fits the live set, so one
   major-heap increment (15 %, >= 1 MB) alone crossed a 1 MB slack.
   The 32-tier idle CPU / first-key latency itself was the transcript
   re-rendering every frame (Tui_message.height_cache), not this. *)
let slack_mb () = by_tier ~full:4 ~t128:4 ~t64:2 ~t32:2 ()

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
    if now -. !last_compact_at >= compact_every () then begin
      let heap = (Gc.quick_stat ()).Gc.heap_words in
      let base = !baseline_heap_words in
      let slack = (slack_mb () * 1024 * 1024) / word_bytes in
      let grown =
        heap > base + (base / growth_div ()) + slack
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
        Gc.minor_heap_size =
          max saved.Gc.minor_heap_size
            (by_tier ~full:(1 lsl 20) ~t128:(1 lsl 20) ~t64:(1 lsl 18)
               ~t32:(1 lsl 16) ());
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
