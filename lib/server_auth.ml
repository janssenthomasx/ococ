(* Server auth, mirroring packages/server/src/auth.ts: fixed
   "opencode" username, password-derived session tokens and
   path-scoped file tickets (HMAC-SHA256, base64url MAC). *)

let session_cookie_seconds = 400 * 24 * 60 * 60
let file_ticket_ttl_seconds = 60 * 60
let session_key_label = "opencode-session-v1"
let file_ticket_key_label = "opencode-machine-file-v1"

type config = { password : string option; username : string }

let password_of config =
  match config.password with
  | None | Some "" -> None
  | Some password -> Some password

let required config = password_of config <> None

let base64url_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then
        Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let sign ?(label = session_key_label) password payload =
  let key = Provider_bedrock.hmac_sha256 ~key:password label in
  base64url_encode (Provider_bedrock.hmac_sha256 ~key payload)

(* Constant-time equality (audit S5): xor-fold every byte of
   the fixed-length digests; no early exit on first mismatch. *)
let ct_equal a b =
  let la = String.length a and lb = String.length b in
  let diff = ref (la lxor lb) in
  for i = 0 to max la lb - 1 do
    let ca = if i < la then Char.code a.[i] else 0 in
    let cb = if i < lb then Char.code b.[i] else 0 in
    diff := !diff lor (ca lxor cb)
  done;
  !diff = 0

let equal_secret actual expected =
  ct_equal
    (Provider_bedrock.sha256_raw actual)
    (Provider_bedrock.sha256_raw expected)

(* verifySignature: "<digits>.<mac>", safe-integer timestamp,
   constant-shape MAC comparison. Returns the timestamp. *)
let verify_signature token mac =
  match String.split_on_char '.' token with
  | [ stamp; actual ]
    when stamp <> ""
         && String.for_all (fun c -> c >= '0' && c <= '9') stamp -> (
      match int_of_string_opt stamp with
      | Some timestamp when timestamp >= 0 ->
          let expected = mac stamp in
          if ct_equal actual expected
          then Some timestamp
          else None
      | _ -> None)
  | _ -> None

let issue_session config ~now_ms =
  match password_of config with
  | None -> None
  | Some password ->
      let stamp =
        string_of_int (now_ms / 1000 + session_cookie_seconds)
      in
      Some (stamp ^ "." ^ sign password stamp)

let verify_session token config =
  match password_of config with
  | None -> false
  | Some password ->
      verify_signature token (fun stamp -> sign password stamp) <> None

let issue_file_ticket config ~path ~now_ms =
  match password_of config with
  | None -> None
  | Some password ->
      let expires = now_ms / 1000 + file_ticket_ttl_seconds in
      let stamp = string_of_int expires in
      Some
        ( stamp
          ^ "."
          ^ sign ~label:file_ticket_key_label password (stamp ^ "\n" ^ path),
          expires * 1000 )

let verify_file_ticket ticket ~path config ~now_ms =
  match password_of config with
  | None -> false
  | Some password -> (
      match
        verify_signature ticket (fun stamp ->
            sign ~label:file_ticket_key_label password (stamp ^ "\n" ^ path))
      with
      | Some expires -> expires * 1000 > now_ms
      | None -> false)

(* Session tokens are accepted anywhere the password is. *)
let authorized ~username ~password config =
  match password_of config with
  | None -> false
  | Some expected ->
      let user_ok = ct_equal username config.username in
      let pass_ok =
        equal_secret password expected || verify_session password config
      in
      user_ok && pass_ok
