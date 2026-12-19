(* Canonical-output oracle for the state_group differential.
   Instantiates the original with int domains and the same
   transform algebra as the SLA port (add/set/fail). *)
open State_group

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let add n v = ignore v; n
let () = ignore add

(* int domain: value is an int ref cell folded by transforms.
   Transforms receive the fresh cell from initial. *)
let mk_domain name init notify_counter notify_fail =
  create_domain ~name
    ~initial:(fun () -> ref init)
    ~notify:(fun () ->
      incr notify_counter;
      if notify_fail then failwith "notify-boom")

let t_add n (v : int ref) = v := !v + n
let t_set n (v : int ref) = v := n
let t_fail msg (_ : int ref) = failwith msg

let failures = ref []

let () =
  let na = ref 0 and nb = ref 0 in
  let a = mk_domain "a" 10 na false in
  let b = mk_domain "b" 100 nb false in
  let g =
    group (fun f refresh ->
        failures := (f.state, f.message) :: !failures;
        refresh ())
  in
  let show tag =
    Printf.printf "%s a=%d b=%d na=%d nb=%d\n" tag !(get a) !(get b) !na !nb
  in
  show "s0";
  let r1 = transform_grouped g a (t_add 5) in
  show "s1";
  let _r2 = transform_grouped g b (t_add 1) in
  show "s2";
  let _r3 = transform_grouped g a (t_set 7) in
  show "s3";
  (* Plain transform on b. *)
  let rp = transform_plain b (t_add 1000) in
  show "s4";
  rp.dispose ();
  show "s5";
  (* Grouped failing transform disables the group: both domains
     lose grouped transforms, failure reported once, refresh
     notifies a and b once each. *)
  let _r4 = transform_grouped g a (t_fail "boom") in
  show "s6";
  Printf.printf "failures %d\n" (List.length !failures);
  List.iter
    (fun (st, msg) -> Printf.printf "failure %s %s\n" (esc st) (esc msg))
    (List.rev !failures);
  (* Disabled group ignores later registrations. *)
  let _r5 = transform_grouped g a (t_add 50) in
  show "s7";
  (* Dispose of an already-detached registration is harmless. *)
  r1.dispose ();
  show "s8";
  (* Plain failing transform raises, value unchanged. *)
  (try
     ignore (transform_plain a (t_fail "plain-boom"));
     Printf.printf "plain-fail no-raise\n"
   with Failure msg -> Printf.printf "plain-fail raised %s\n" (esc msg));
  show "s9";
  (* reload plain with a failing transform still registered
     (the plain fail above stayed registered) raises. *)
  (try
     reload a;
     Printf.printf "reload no-raise\n"
   with Failure msg -> Printf.printf "reload raised %s\n" (esc msg));
  show "s10";
  (* reload_grouped with a fresh group disables instead. *)
  let g2 =
    group (fun f refresh ->
        failures := (f.state, f.message) :: !failures;
        refresh ())
  in
  reload_grouped g2 a;
  show "s11";
  Printf.printf "failures2 %d\n" (List.length !failures);
  List.iter
    (fun (st, msg) -> Printf.printf "failure %s %s\n" (esc st) (esc msg))
    (List.rev !failures);
  (* Notify failure after successful replay propagates, no
     disable: fresh domain c with failing notify, grouped. *)
  let nc = ref 0 in
  let c = mk_domain "c" 3 nc true in
  let g3 =
    group (fun f refresh ->
        failures := (f.state, f.message) :: !failures;
        refresh ())
  in
  (try
     ignore (transform_grouped g3 c (t_add 4));
     Printf.printf "notify-fail no-raise\n"
   with Failure msg -> Printf.printf "notify-fail raised %s\n" (esc msg));
  Printf.printf "s12 c=%d nc=%d failures %d\n" !(get c) !nc
    (List.length !failures);
  (* Group still enabled: another grouped transform applies. *)
  (try ignore (transform_grouped g3 c (t_add 1)) with Failure _ -> ());
  Printf.printf "s13 c=%d nc=%d\n" !(get c) !nc;
  (* Batch coalescing: nested batches flush once at outermost
     exit, in call order. *)
  let nd = ref 0 in
  let d = mk_domain "d" 0 nd false in
  batch (fun () ->
      notify_batched d;
      batch (fun () -> notify_batched d);
      Printf.printf "inbatch nd=%d\n" !nd;
      notify_batched d);
  Printf.printf "afterbatch nd=%d\n" !nd;
  notify_batched d;
  Printf.printf "afterplain nd=%d\n" !nd
