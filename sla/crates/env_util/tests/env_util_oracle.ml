(* Oracle for env_util: List.assoc_opt + Sys.getenv_opt.
   Runner sets OCOC_T1=hello, OCOC_T2= (empty), OCOC_T3 unset. *)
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

let opt_esc = function Some s -> esc s | None -> "-"

let assoc_case env name =
  Printf.printf "assoc(%s)=%s\n" (esc name) (opt_esc (List.assoc_opt name env))

let sys_case name =
  Printf.printf "sys(%s)=%s\n" (esc name) (opt_esc (Sys.getenv_opt name))

let () =
  let env = [ ("A", "1"); ("B", ""); ("A", "2"); ("", "emptykey") ] in
  assoc_case env "A";
  assoc_case env "B";
  assoc_case env "C";
  assoc_case env "";
  assoc_case env "a";
  sys_case "OCOC_T1";
  sys_case "OCOC_T2";
  sys_case "OCOC_T3"
