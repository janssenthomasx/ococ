(* Differential oracle for the tui_slot crate. The runner
   compiles the verbatim lib/tui_slot.ml with the generated
   case tables (tui_slot_cases.ml) and this file. Output
   mirrors tui_slot_harness.sla line for line. *)

(* Length-prefixed canonical form: "<len>:<escaped>" where
   escaped keeps printable bytes (32..126) except backslash,
   doubles backslash, and writes every other byte as \xNN. *)
let esc s =
  let b = Buffer.create (String.length s + 8) in
  Buffer.add_string b (string_of_int (String.length s));
  Buffer.add_char b ':';
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let claim_canon (c : Tui_slot.claim) =
  Printf.sprintf "(%s,%s,%s)" (esc c.placement) (esc c.path) (esc c.text)

let claims_canon cs =
  "[" ^ String.concat "," (List.map claim_canon cs) ^ "]"

let strs_canon ss = "[" ^ String.concat "," (List.map esc ss) ^ "]"

let opt_claim_canon = function
  | Some c -> claim_canon c
  | None -> "-"

let bool_str b = if b then "1" else "0"

let children = [ "HOST"; ""; "tail" ]

let print_case idx (paths, claim_triples, probe_paths) =
  let claims =
    List.map
      (fun (placement, path, text) -> { Tui_slot.placement; path; text })
      claim_triples
  in
  Printf.printf "CASE %d\n" idx;
  Printf.printf "PATHS %s\n" (strs_canon paths);
  Printf.printf "CLAIMS %s\n" (claims_canon claims);
  let resolved = Tui_slot.resolve ~paths claims in
  Printf.printf "SLOTTED %d\n" (List.length resolved.slotted);
  List.iter
    (fun (path, (slot : Tui_slot.slotted)) ->
      Printf.printf "SLOT %s B=%s P=%s A=%s F=%s R=%s\n" (esc path)
        (claims_canon slot.before) (claims_canon slot.prepend)
        (claims_canon slot.append) (claims_canon slot.after)
        (opt_claim_canon slot.replace))
    resolved.slotted;
  Printf.printf "SUPPRESSED %d\n" (List.length resolved.suppressed);
  List.iter
    (fun (s : Tui_slot.suppressed) ->
      Printf.printf "SUP %s BY %s\n" (claim_canon s.claim)
        (opt_claim_canon s.by))
    resolved.suppressed;
  Printf.printf "DEGRADED %d\n" (List.length resolved.degraded);
  List.iter
    (fun (d : Tui_slot.degraded) ->
      Printf.printf "DEG %s TO %s\n" (claim_canon d.claim) (esc d.to_path))
    resolved.degraded;
  List.iter
    (fun path ->
      Printf.printf "COMPOSE %s %s\n" (esc path)
        (strs_canon (Tui_slot.compose_lines resolved path children));
      Printf.printf "INLINE %s %s\n" (esc path)
        (esc (Tui_slot.compose_inline resolved path children)))
    probe_paths

let () =
  List.iteri print_case Tui_slot_cases.cases;
  for h = 0 to 1 do
    for s = 0 to 1 do
      Printf.printf "MOUNTED %d %d %s\n" h s
        (strs_canon
           (Tui_slot.mounted_paths ~home:(h = 1) ~sidebar:(s = 1)))
    done
  done;
  List.iter
    (fun p ->
      Printf.printf "VALID %s %s\n" (esc p)
        (bool_str (Tui_slot.valid_path p)))
    Tui_slot_cases.valid_probes;
  List.iter
    (fun (a, p) ->
      Printf.printf "CONTAINS %s %s %s\n" (esc a) (esc p)
        (bool_str (Tui_slot.contains a p)))
    Tui_slot_cases.contains_probes;
  List.iter
    (fun p -> Printf.printf "DEPTH %s %d\n" (esc p) (Tui_slot.depth p))
    Tui_slot_cases.depth_probes;
  List.iter
    (fun (p, ps) ->
      let result =
        match Tui_slot.surviving_ancestor p ps with
        | Some a -> esc a
        | None -> "-"
      in
      Printf.printf "ANCESTOR %s %s -> %s\n" (esc p) (strs_canon ps) result)
    Tui_slot_cases.ancestor_probes;
  List.iter
    (fun texts ->
      let claims =
        List.map
          (fun text -> { Tui_slot.placement = ""; path = ""; text })
          texts
      in
      Printf.printf "LINES %s -> %s\n" (strs_canon texts)
        (strs_canon (Tui_slot.lines_of_claims claims)))
    Tui_slot_cases.lines_probes
