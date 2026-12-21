(* Face: Server_auth with scripted HMAC (deterministic digest stand-in;
   both oracle faces and SLA mirror use the same script). *)
type config = { password : string option; username : string }
let session_cookie_seconds = 400 * 24 * 60 * 60
let file_ticket_ttl_seconds = 60 * 60
let session_key_label = "opencode-session-v1"
let file_ticket_key_label = "opencode-machine-file-v1"
let password_of config = match config.password with Some "" -> None | other -> other
let required config = password_of config <> None
let base64url_encode s =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i+1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i+2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3) end in
  go 0; Buffer.contents buf
let scripted_hmac ~key msg =
  let out = Bytes.create 32 in
  let seed = ref 5381 in
  String.iter (fun c -> seed := (!seed * 33 + Char.code c) land 0x3fffffff) (key ^ "\x00" ^ msg);
  for i = 0 to 31 do
    seed := (!seed * 1103515245 + 12345) land 0x3fffffff;
    Bytes.set out i (Char.chr ((!seed lsr 8) land 0xff))
  done;
  Bytes.to_string out
let sign ?(label = session_key_label) password payload =
  let key = scripted_hmac ~key:password label in
  base64url_encode (scripted_hmac ~key payload)
let ct_equal a b =
  let la = String.length a and lb = String.length b in
  let diff = ref (la lxor lb) in
  for i = 0 to max la lb - 1 do
    let ca = if i < la then Char.code a.[i] else 0 in
    let cb = if i < lb then Char.code b.[i] else 0 in
    diff := !diff lor (ca lxor cb)
  done;
  !diff = 0
let equal_secret actual expected = ct_equal actual expected
let split_token token =
  match String.rindex_opt token '.' with
  | Some i -> Some (String.sub token 0 i, String.sub token (i+1) (String.length token - i - 1))
  | None -> None
let verify_signature token mac =
  match split_token token with
  | Some (stamp, sig_) -> ct_equal sig_ (mac stamp)
  | None -> false
let issue_session config ~now_ms =
  match password_of config with
  | None -> None
  | Some password ->
      let stamp = string_of_int (now_ms / 1000 + session_cookie_seconds) in
      Some (stamp ^ "." ^ sign password stamp)
let verify_session token config =
  match password_of config with
  | None -> false
  | Some password -> verify_signature token (fun stamp -> sign password stamp)
let issue_file_ticket config ~path ~now_ms =
  match password_of config with
  | None -> None
  | Some password ->
      let expires = now_ms / 1000 + file_ticket_ttl_seconds in
      let stamp = string_of_int expires in
      Some (stamp ^ "." ^ sign ~label:file_ticket_key_label password (stamp ^ "
" ^ path), expires * 1000)
let verify_file_ticket ticket ~path config ~now_ms =
  match password_of config with
  | None -> false
  | Some password ->
      (match split_token ticket with
       | Some (stamp, sig_) ->
           (match int_of_string_opt stamp with
            | Some expires when expires * 1000 > now_ms ->
                ct_equal sig_ (sign ~label:file_ticket_key_label password (stamp ^ "
" ^ path))
            | _ -> false)
       | None -> false)
let authorized ~username ~password config =
  match password_of config with
  | None -> false
  | Some expected -> ct_equal username config.username && (ct_equal password expected || verify_session password config)
