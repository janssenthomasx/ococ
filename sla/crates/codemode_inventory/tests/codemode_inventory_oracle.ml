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

let shape_name = function
  | Codemode_inventory.Plain -> "Plain"
  | Codemode_inventory.Idempotent -> "Idempotent"
  | Codemode_inventory.Durable -> "Durable"

let reg name codemode execute_idempotent execute_durable =
  Codemode_inventory.registration ?codemode ~execute_idempotent ~execute_durable ~name
    ~description:"d" ()

let obj1 key value = Json.Object [ (key, value) ]
let obj_dup a b = Json.Object [ ("idempotent", Json.Bool a); ("idempotent", Json.Bool b) ]

let () =
  let cases =
    [
      reg "absent" None false false;
      reg "true" (Some (Json.Bool true)) false false;
      reg "obj-true" (Some (obj1 "idempotent" (Json.Bool true))) false false;
      reg "obj-false" (Some (obj1 "idempotent" (Json.Bool false))) false false;
      reg "obj-string" (Some (obj1 "idempotent" (Json.String "true"))) false false;
      reg "obj-missing" (Some (obj1 "other" (Json.Bool true))) false false;
      reg "dup-false-true" (Some (obj_dup false true)) false false;
      reg "dup-true-false" (Some (obj_dup true false)) false false;
      reg "exec-idem" None true false;
      reg "durable-obj" (Some (obj1 "idempotent" (Json.Bool true))) false true;
      reg "durable-exec" None true true;
      reg "array" (Some (Json.Array [])) false false;
    ]
  in
  List.iteri
    (fun i r ->
      Printf.printf "C%d name=%s idem=%d shape=%s tag=%s\n" i (esc r.Codemode_inventory.name)
        (if Codemode_inventory.code_mode_idempotent r then 1 else 0)
        (shape_name (Codemode_inventory.adapt r))
        (match Codemode_inventory.execute_tag (Codemode_inventory.adapt r) with
        | Some s -> esc s
        | None -> "-"))
    cases;
  Printf.printf "INV%s\n"
    (String.concat ""
       (List.map
          (fun (name, shape) -> " " ^ esc name ^ ":" ^ shape_name shape)
          (Codemode_inventory.inventory_tools cases)))
