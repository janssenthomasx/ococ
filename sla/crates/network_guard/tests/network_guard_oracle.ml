(* Differential oracle for the network_guard crate. *)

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

let host_line tag url =
  Printf.printf "%s host %s -> %s loop=%s\n" tag (esc url)
    (esc (Network_guard.hostname_of_url url))
    (if Network_guard.is_loopback_url url then "true" else "false")

let urls =
  [
    "https://models.opencode.ai/api.json";
    "http://127.0.0.1:1234/";
    "http://localhost:4096/x";
    "http://[::1]:4096/x";
    "https://example.invalid/";
    "localhost";
    "LOCALHOST";
    "http://LOCALHOST:80/";
    "http://127.0.0.1.evil.com/";
    "http://user:pass@example.com:8080/p?q=1";
    "http://user@[::1]:8080/";
    "http://[::1";
    "a:b";
    "://x";
    "";
    "http://";
    "http://a@b@c/";
    "ftp://127.0.0.1:21/x";
    "::1";
    "http://::1/";
    "https://sub.localhost/";
    "http://127.0.0.1:1234";
    "http:/one-slash";
    "x://[fe80::1%25eth0]:9/";
    "http://example.com@127.0.0.1/";
    "http://127.0.0.1@example.com/";
    "http://[]/";
    "http://[a]b/";
    "http://a:b:c/";
    "http://h/p@th";
  ]

let () =
  List.iteri (fun i u -> host_line (Printf.sprintf "H%02d" i) u) urls;
  let violations = ref [] in
  let fetch ~method_:_ url = Ok ("real:" ^ url) in
  let refuse_line tag method_ url =
    (match Network_guard.refuse_network ~violations ~fetch ~method_ url with
     | Error message ->
         Printf.printf "%s refuse %s %s -> Error %s violations=%d\n" tag
           (esc method_) (esc url) (esc message) (List.length !violations)
     | Ok value ->
         Printf.printf "%s refuse %s %s -> Ok %s violations=%d\n" tag
           (esc method_) (esc url) (esc value) (List.length !violations))
  in
  refuse_line "R0" "GET" "https://models.opencode.ai/api.json";
  refuse_line "R1" "POST" "https://example.invalid/";
  refuse_line "R2" "GET" "http://127.0.0.1:1234/";
  refuse_line "R3" "DELETE" "http://[::1]/x";
  refuse_line "R4" "PUT" "http://localhost.evil.com/";
  Printf.printf "R5 violations-list -> %s\n"
    (String.concat " | " (List.map esc !violations))
