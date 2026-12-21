let esc s = String.concat "" (List.init (String.length s) (fun i -> match s.[i] with '\\' -> "\\\\" | '\n' -> "\\n" | '\r' -> "\\r" | c when Char.code c < 32 || Char.code c >= 127 -> Printf.sprintf "\\x%02x" (Char.code c) | c -> String.make 1 c))
let () =
  Printf.printf "constants %d %d\n" Oauth_exec.attempt_lifetime_ms Oauth_exec.polling_safety_margin_ms;
  Printf.printf "url-encode %s\n" (Oauth_exec.url_encode "a b/c?d=e&f");
  Printf.printf "url-decode %s\n" (Oauth_exec.url_decode "a+b%2Fc%3Fd");
  Printf.printf "form %s\n" (Oauth_exec.form_encode [("grant_type","authorization_code");("code","a b")]);
  Printf.printf "query %s\n" (String.concat "," (List.map (fun (k,v) -> k ^ "=" ^ v) (Oauth_exec.query_params "https://x.test/cb?code=abc&state=xyz")));
  Printf.printf "origin %s %s\n" (match Oauth_exec.origin_of "https://x.test:8443/cb?x=1" with Some s -> s | None -> "none") (match Oauth_exec.host_of "https://x.test:8443/cb" with Some s -> s | None -> "none");
  Printf.printf "base64 %s %s\n" (Oauth_exec.base64_encode "hello?") (Oauth_exec.base64url_decode "aGVsbG8_");
  Printf.printf "pasted %s\n" (match Oauth_exec.pasted ~state:"xyz" "https://x.test/cb?code=abc&state=xyz" with Ok (`Code (_, code)) -> code | Ok (`Provider_error (_, e)) -> "provider:" ^ e | Error e -> "error:" ^ e);
  Printf.printf "pasted-bad %s\n" (match Oauth_exec.pasted ~state:"xyz" "not a url" with Ok (`Code (_, code)) -> code | Ok (`Provider_error (_, e)) -> "provider:" ^ e | Error e -> "error:" ^ e);
  Printf.printf "page %s\n" (esc (Oauth_exec.page_success (Some "Poe")));
  ()
