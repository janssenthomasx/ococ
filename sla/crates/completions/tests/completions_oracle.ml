(* Canonical-output oracle for the completions differential. *)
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

let opt = function None -> "-" | Some s -> esc s

let inputs =
  [ "bash"; "sh"; "zsh"; "fish"; "powershell"; "pwsh"; ""; "BASH"; "bash ";
    "tcsh"; "a\"b"; "a\\b"; "a\nb"; "\xc3\xa9"; "a\x00b"; "\x7f"; "\x01\x02" ]

let () =
  Printf.printf "shells %s\n"
    (String.concat "," (List.map esc Completions.shells));
  List.iteri
    (fun i v ->
      Printf.printf "norm %d %s\n" i (opt (Completions.normalize v));
      Printf.printf "inv %d %s\n" i (esc (Completions.invalid_message v)))
    inputs;
  Printf.printf "missing %s\n" (esc Completions.missing_message);
  List.iter
    (fun sh ->
      match Completions.script sh with
      | None -> Printf.printf "script %s none\n" sh
      | Some s ->
          Printf.printf "script %s len %d\n" sh (String.length s);
          let n = String.length s in
          let i = ref 0 and k = ref 0 in
          while !i < n do
            let take = min 512 (n - !i) in
            let fnv = ref 1469598103934665603L in
            let wsum = ref 0L in
            for j = 0 to take - 1 do
              let b = Int64.of_int (Char.code s.[!i + j]) in
              fnv := Int64.mul (Int64.logxor !fnv b) 1099511628211L;
              wsum := Int64.add !wsum (Int64.mul b (Int64.of_int (j + 1)))
            done;
            Printf.printf "chunk %s %d %Ld %Ld\n" sh !k !fnv !wsum;
            i := !i + take;
            incr k
          done)
    [ "bash"; "zsh"; "fish"; "powershell"; "sh"; "pwsh"; "tcsh" ]
