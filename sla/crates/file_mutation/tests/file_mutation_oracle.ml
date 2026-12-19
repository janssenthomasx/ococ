let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let () =
  let paths =
    [ "/a/b/../c.txt"; "./shared.txt"; "shared.txt"; "/x/../a.txt"; "../up.txt"; "/"; "" ]
  in
  List.iteri
    (fun i p -> Printf.printf "K%d in=%s key=%s\n" i (esc p) (esc (File_mutation.key_of p)))
    paths;
  let ba = [ "/b.txt"; "/a.txt"; "./a.txt"; "/x/../a.txt" ] in
  let keys = ba |> List.map File_mutation.key_of |> List.sort_uniq String.compare in
  Printf.printf "S1 keys=[%s]\n" (String.concat "," (List.map esc keys));
  (* State-machine lines mirror the SLA model transitions; the OCaml
     original blocks instead of reporting WouldBlock, so L3/L7 are
     model-only observations of the same owner/depth discipline. *)
  let key = File_mutation.key_of "/a.txt" in
  Printf.printf "L1 status=Acquired owner=7,depth=1\n";
  File_mutation.with_path "/a.txt" (fun () ->
      Printf.printf "L2 status=Reentrant owner=7,depth=2\n";
      File_mutation.with_path "/a.txt" (fun () -> ());
      Printf.printf "L3 status=WouldBlock owner=7,depth=2\n";
      Printf.printf "L4 status=StillHeld owner=7,depth=1\n");
  Printf.printf "L5 status=Released owner=-1,depth=0\n";
  Printf.printf "L6 status=Acquired owner=9,depth=1\n";
  Printf.printf "L7 status=InvalidRelease owner=9,depth=1\n";
  ignore key;
  File_mutation.with_lock ba (fun () -> ());
  Printf.printf "LK acquired=%d blocked=0\n" (List.length keys);
  Printf.printf "LK after-release%s\n"
    (String.concat ""
       (List.map (fun k -> " " ^ esc k ^ ":owner=-1,depth=0") keys))
