open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

(* par80: TUI startup background spin. The catalog decode loop now
   yields per provider so the UI thread echoes keys during cold
   load; decode results must be unchanged. *)
let () =
  let snapshot id =
    Printf.sprintf
      {|{"info":{"id":"%s","name":"%s"},"models":[]}|} id id
  in
  let text =
    "[" ^ String.concat "," (List.init 50 (fun i -> snapshot (Printf.sprintf "p%d" i))) ^ "]"
  in
  (match Models_catalog.catalog_of_json_text text with
   | Some catalog -> check "decode count" (List.length catalog = 50)
   | None -> failwith "decode returned None");
  check "invalid rejected"
    (Models_catalog.catalog_of_json_text "[{\"info\":{}}]" = None);
  check "empty array"
    (Models_catalog.catalog_of_json_text "[]" = Some []);
  print_endline "par80 ok"
