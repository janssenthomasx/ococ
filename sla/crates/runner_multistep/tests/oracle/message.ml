type model_ref = { id : string; providerID : string; variant : string option }

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

type t = { mid : string }
