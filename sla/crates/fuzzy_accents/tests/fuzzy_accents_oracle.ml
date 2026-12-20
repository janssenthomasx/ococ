(* Differential oracle for the fuzzy_accents crate: dumps the
   whole fold table and probes lookups, mirroring
   fuzzy_accents_harness.sla. Values print as byte lists so
   UTF-8 content compares exactly. *)

let bytes s =
  String.concat "," (List.init (String.length s) (fun i -> string_of_int (Char.code s.[i])))

let lookup cp =
  let found = ref None in
  Array.iteri (fun i (k, v) -> if k = cp then found := Some (i, v)) Fuzzy_accents.fold;
  !found

let () =
  Printf.printf "count %d\n" (Array.length Fuzzy_accents.fold);
  Array.iteri
    (fun i (cp, v) -> Printf.printf "e %d %d [%s]\n" i cp (bytes v))
    Fuzzy_accents.fold;
  let probes =
    [ 0; 65; 0xc0; 0xc6; 0xd0; 0xdf; 0xe6; 0xff; 0x100; 0x131; 0x17f;
      0x1e2; 0x1ee; 0x300; 0x36f; 0x370; 0x1e00; 0x1e9b; 0x1ef9; 0x1efa;
      0x212a; 0x212b; 0x212c; 0x10ffff; -1 ]
  in
  List.iter
    (fun cp ->
      match lookup cp with
      | Some (i, v) -> Printf.printf "p %d some %d [%s]\n" cp i (bytes v)
      | None -> Printf.printf "p %d none\n" cp)
    probes
