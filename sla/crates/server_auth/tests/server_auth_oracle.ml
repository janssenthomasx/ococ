(* Differential oracle for the server_auth crate: prints the
   canonical lines server_auth_harness.sla prints, computed by
   the OCaml original (lib/server_auth.ml + the extracted
   Provider_bedrock crypto section). *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let line2 tag v = Printf.printf "%s=%s\n" tag (esc v)
let lineb tag v = line2 tag (if v then "true" else "false")
let linei tag v = line2 tag (string_of_int v)

let line_opt tag = function
  | Some s -> line2 tag s
  | None -> line2 tag "None"

let line_opti tag = function
  | Some n -> linei tag n
  | None -> line2 tag "None"

let bytes_range n = String.init n (fun i -> Char.chr (i mod 256))
let repeat_byte b n = String.make n (Char.chr b)

let cfg password : Server_auth.config = { password; username = "opencode" }

let () =
  line2 "sha_empty" (Provider_bedrock.sha256_hex "");
  line2 "sha_abc" (Provider_bedrock.sha256_hex "abc");
  line2 "sha_55" (Provider_bedrock.sha256_hex (repeat_byte 97 55));
  line2 "sha_56" (Provider_bedrock.sha256_hex (repeat_byte 97 56));
  line2 "sha_64" (Provider_bedrock.sha256_hex (repeat_byte 97 64));
  line2 "sha_65" (Provider_bedrock.sha256_hex (repeat_byte 97 65));
  line2 "sha_1000" (Provider_bedrock.sha256_hex (bytes_range 1000));
  line2 "sha_bin256" (Provider_bedrock.sha256_hex (bytes_range 256));
  let hmac k m = Provider_bedrock.hex_of_raw (Provider_bedrock.hmac_sha256 ~key:k m) in
  line2 "hmac_short" (hmac "key" "msg");
  line2 "hmac_emptykey" (hmac "" "msg");
  line2 "hmac_emptymsg" (hmac "key" "");
  line2 "hmac_longkey" (hmac (repeat_byte 107 100) "msg");
  line2 "hmac_64key" (hmac (repeat_byte 107 64) "msg");
  line2 "hmac_65key" (hmac (repeat_byte 107 65) "msg");
  line2 "b64_0" (Server_auth.base64url_encode "");
  line2 "b64_1" (Server_auth.base64url_encode (bytes_range 1));
  line2 "b64_2" (Server_auth.base64url_encode (bytes_range 2));
  line2 "b64_3" (Server_auth.base64url_encode (bytes_range 3));
  line2 "b64_4" (Server_auth.base64url_encode (bytes_range 4));
  line2 "b64_5" (Server_auth.base64url_encode (bytes_range 5));
  line2 "b64_6" (Server_auth.base64url_encode (bytes_range 6));
  line2 "b64_7" (Server_auth.base64url_encode (bytes_range 7));
  line2 "b64_ff" (Server_auth.base64url_encode (repeat_byte 255 5));
  line2 "b64_text" (Server_auth.base64url_encode "hello world?");
  lineb "ct_eq" (Server_auth.ct_equal "abc" "abc");
  lineb "ct_ne" (Server_auth.ct_equal "abc" "abd");
  lineb "ct_len" (Server_auth.ct_equal "abc" "abcd");
  lineb "ct_empty" (Server_auth.ct_equal "" "");
  lineb "ct_empty1" (Server_auth.ct_equal "" "a");
  lineb "sec_eq" (Server_auth.equal_secret "pw" "pw");
  lineb "sec_ne" (Server_auth.equal_secret "pw" "px");
  lineb "sec_empty" (Server_auth.equal_secret "" "");
  line_opt "pw_none" (Server_auth.password_of (cfg None));
  line_opt "pw_empty" (Server_auth.password_of (cfg (Some "")));
  line_opt "pw_set" (Server_auth.password_of (cfg (Some "secret")));
  lineb "req_none" (Server_auth.required (cfg None));
  lineb "req_empty" (Server_auth.required (cfg (Some "")));
  lineb "req_set" (Server_auth.required (cfg (Some "secret")));
  line2 "sign1" (Server_auth.sign "secret" "1700000000");
  line2 "sign_label"
    (Server_auth.sign ~label:Server_auth.file_ticket_key_label "secret"
       "1700000000\n/etc/passwd");
  line_opt "sess_none" (Server_auth.issue_session (cfg None) ~now_ms:1700000000000);
  line_opt "sess_empty"
    (Server_auth.issue_session (cfg (Some "")) ~now_ms:1700000000000);
  line_opt "sess_0" (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:0);
  line_opt "sess_999" (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:999);
  line_opt "sess_1000" (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:1000);
  line_opt "sess_now"
    (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:1700000000000);
  line_opt "sess_neg1" (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:(-1));
  line_opt "sess_neg1000"
    (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:(-1000));
  line_opt "sess_neg1001"
    (Server_auth.issue_session (cfg (Some "secret")) ~now_ms:(-1001));
  let tok =
    match Server_auth.issue_session (cfg (Some "secret")) ~now_ms:1700000000000 with
    | Some t -> t
    | None -> "BAD"
  in
  lineb "vs_ok" (Server_auth.verify_session tok (cfg (Some "secret")));
  lineb "vs_wrongpw" (Server_auth.verify_session tok (cfg (Some "other")));
  lineb "vs_nopw" (Server_auth.verify_session tok (cfg None));
  line_opti "vsg_ok"
    (Server_auth.verify_signature tok (fun stamp -> Server_auth.sign "secret" stamp));
  lineb "vs_tamper" (Server_auth.verify_session (tok ^ "x") (cfg (Some "secret")));
  let vsg t =
    Server_auth.verify_signature t (fun stamp -> Server_auth.sign "secret" stamp)
  in
  line_opti "vsg_3parts" (vsg "1.2.3");
  line_opti "vsg_nodot" (vsg "123");
  line_opti "vsg_dotonly" (vsg ".");
  line_opti "vsg_emptystamp" (vsg ".abc");
  line_opti "vsg_emptymac" (vsg "123.");
  line_opti "vsg_alpha" (vsg "12a3.abc");
  line_opti "vsg_space" (vsg " 123.abc");
  line_opti "vsg_plus" (vsg "+123.abc");
  line_opti "vsg_overflow"
    (vsg ("4611686018427387904." ^ Server_auth.sign "secret" "4611686018427387904"));
  line_opti "vsg_maxint"
    (vsg ("4611686018427387903." ^ Server_auth.sign "secret" "4611686018427387903"));
  line_opti "vsg_leadzero" (vsg ("00123." ^ Server_auth.sign "secret" "00123"));
  line_opti "vsg_huge" (vsg "99999999999999999999999999.abc");
  (match
     Server_auth.issue_file_ticket (cfg (Some "secret")) ~path:"/tmp/file.txt"
       ~now_ms:1700000000000
   with
   | Some (token, expires) ->
       line2 "ft_token" token;
       linei "ft_expires" expires;
       lineb "ft_verify_before"
         (Server_auth.verify_file_ticket token ~path:"/tmp/file.txt"
            (cfg (Some "secret")) ~now_ms:(expires - 1));
       lineb "ft_verify_at"
         (Server_auth.verify_file_ticket token ~path:"/tmp/file.txt"
            (cfg (Some "secret")) ~now_ms:expires);
       lineb "ft_verify_after"
         (Server_auth.verify_file_ticket token ~path:"/tmp/file.txt"
            (cfg (Some "secret")) ~now_ms:(expires + 1));
       lineb "ft_verify_path"
         (Server_auth.verify_file_ticket token ~path:"/tmp/other.txt"
            (cfg (Some "secret")) ~now_ms:1700000000000);
       lineb "ft_verify_nopw"
         (Server_auth.verify_file_ticket token ~path:"/tmp/file.txt" (cfg None)
            ~now_ms:1700000000000)
   | None -> line2 "ft_token" "None");
  (match Server_auth.issue_file_ticket (cfg None) ~path:"/x" ~now_ms:0 with
   | Some _ -> line2 "ft_none" "Some"
   | None -> line2 "ft_none" "None");
  lineb "auth_nopw"
    (Server_auth.authorized ~username:"opencode" ~password:"secret" (cfg None));
  lineb "auth_emptypw"
    (Server_auth.authorized ~username:"opencode" ~password:"" (cfg (Some "")));
  lineb "auth_ok"
    (Server_auth.authorized ~username:"opencode" ~password:"secret"
       (cfg (Some "secret")));
  lineb "auth_wrongpw"
    (Server_auth.authorized ~username:"opencode" ~password:"nope"
       (cfg (Some "secret")));
  lineb "auth_wronguser"
    (Server_auth.authorized ~username:"admin" ~password:"secret"
       (cfg (Some "secret")));
  lineb "auth_token"
    (Server_auth.authorized ~username:"opencode" ~password:tok (cfg (Some "secret")));
  lineb "auth_token_user"
    (Server_auth.authorized ~username:"admin" ~password:tok (cfg (Some "secret")));
  lineb "auth_case"
    (Server_auth.authorized ~username:"OpenCode" ~password:"secret"
       (cfg (Some "secret")))
