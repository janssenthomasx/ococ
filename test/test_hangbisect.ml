(* Pool stdin bounded write: a wedged sqrequest host (nobody
   draining stdin) must not block the requesting thread forever
   on the cancel/request frame -- that left turns stuck in
   Thinking after shell commands (47 vs 24: par66 terminal stop
   aborts every successful stream through pool_cancel). *)
open Ocaml_opencode_lib

let () =
  (* full pipe, no reader: bounded write times out, does not hang *)
  let r, w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock w;
  let filler = String.make 65536 'x' in
  let rec fill () =
    match Unix.write_substring w filler 0 (String.length filler) with
    | _ -> fill ()
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
  in
  fill ();
  let t0 = Unix.gettimeofday () in
  let ok = Provider_transport.write_all_bounded w "cancel-frame" 0.5 in
  let dt = Unix.gettimeofday () -. t0 in
  assert (not ok);
  assert (dt < 2.0);
  Unix.close r;
  Unix.close w;
  (* draining pipe: write succeeds fully *)
  let r, w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock w;
  let payload = String.make 200000 'y' in
  let got = ref 0 in
  let reader =
    Thread.create
      (fun () ->
        let buf = Bytes.create 65536 in
        let rec go acc =
          match Unix.read r buf 0 (Bytes.length buf) with
          | 0 -> got := acc
          | n -> go (acc + n)
        in
        go 0)
      ()
  in
  assert (Provider_transport.write_all_bounded w payload 5.0);
  Unix.close w;
  Thread.join reader;
  assert (!got = 200000);
  Unix.close r;
  print_endline "test_hangbisect ok"
