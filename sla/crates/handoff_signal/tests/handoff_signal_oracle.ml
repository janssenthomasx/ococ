(* Differential oracle for the handoff_signal crate: canonical
   lines from the OCaml original (lib/handoff_signal.ml) driven
   by a ref clock. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let report label t =
  Printf.printf "%s active=%d\n" label (if Handoff_signal.active t then 1 else 0)

let () =
  Printf.printf "ttl_ms=%d\n" Handoff_signal.ttl_ms;
  Printf.printf "refused=%s\n" (esc Handoff_signal.refused);
  let clock = ref 1000 in
  let t = Handoff_signal.make ~now:(fun () -> !clock) () in
  report "H0 fresh" t;
  Handoff_signal.begin_ t;
  report "H1 begun@1000" t;
  clock := 120999;
  report "H2 @120999" t;
  clock := 121000;
  report "H3 @121000-expiry" t;
  clock := 121001;
  report "H4 @121001" t;
  clock := 5000;
  Handoff_signal.begin_ t;
  report "H5 rebegun@5000" t;
  Handoff_signal.clear t;
  report "H6 cleared" t;
  clock := 0;
  report "H7 cleared@0" t;
  let clock = ref 100 in
  let t = Handoff_signal.make ~ttl_ms:5000 ~now:(fun () -> !clock) () in
  Handoff_signal.begin_ t;
  clock := 5099;
  report "H8 ttl5000@5099" t;
  clock := 5100;
  report "H9 ttl5000@5100" t;
  let t0 = Handoff_signal.make ~ttl_ms:0 ~now:(fun () -> !clock) () in
  clock := 42;
  Handoff_signal.begin_ t0;
  report "H10 ttl0@42" t0;
  let tn = Handoff_signal.make ~ttl_ms:(-5) ~now:(fun () -> !clock) () in
  Handoff_signal.begin_ tn;
  report "H11 ttl-5@42" tn;
  let clock = ref 1000 in
  let t = Handoff_signal.make ~ttl_ms:10000 ~now:(fun () -> !clock) () in
  let alias = t in
  Handoff_signal.begin_ alias;
  report "H12 alias-begun orig" t;
  Handoff_signal.clear t;
  report "H13 orig-cleared alias" alias;
  let t = Handoff_signal.make () in
  report "H14 system fresh" t;
  Handoff_signal.begin_ t;
  report "H15 system begun" t;
  Handoff_signal.clear t;
  report "H16 system cleared" t
