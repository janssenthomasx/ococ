(* Differential oracle for the web_shell_snapshot crate. *)

let () =
  Printf.printf "raw_length=%d\n" Web_shell_snapshot.raw_length;
  Printf.printf "b64_length=%d\n" (String.length Web_shell_snapshot.gzip_base64);
  print_endline Web_shell_snapshot.gzip_base64
