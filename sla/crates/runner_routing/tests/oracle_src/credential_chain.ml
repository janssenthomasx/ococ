(* Scripted Credential_chain: queue items carry the produced
   credentials/token or "none". *)
let aws_default_chain ~getenv ~region ?profile () =
  Rrlog.logf "call.credential_chain.aws region=%s profile=%s env_home=%s"
    (Rrlog.esc region) (Rrlog.opt_s profile)
    (Rrlog.opt_s (getenv "HOME"));
  match Rrlog.pop_or "aws_chain" "none" with
  | "none" -> None
  | item ->
      Some
        {
          Provider_bedrock.region;
          access_key_id = Rrlog.field item 0;
          secret_access_key = Rrlog.field item 1;
          session_token =
            (let token = Rrlog.field item 2 in
             if token = "" || token = "-" then None else Some token);
        }

let google_adc_token ~getenv () =
  Rrlog.logf "call.credential_chain.google_adc env_home=%s"
    (Rrlog.opt_s (getenv "HOME"));
  match Rrlog.pop_or "google_adc" "none" with
  | "none" -> None
  | token -> Some token
