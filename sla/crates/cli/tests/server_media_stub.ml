type error =
  | Unavailable of { message : string; service : string option }
  | Provider_request of { provider : string; reason : string; message : string; status : int option; retry_after_ms : int option }
  | Video_not_found of { message : string }
  | Invalid_request of { message : string; field : string option }
  | Model_not_found of { message : string }
  | Unsupported_model of { message : string }
type model_ref = { provider : string; id : string; variant : string option }
