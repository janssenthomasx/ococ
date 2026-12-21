let base64url s = s
let base64url_decode s = Some s
let new_code_verifier () = "verifier"
let code_challenge _ = "challenge"
let new_state () = "state"
let random_bytes n = String.make n 'r'
let sha256 s = s
