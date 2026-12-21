let aws_default_chain ~getenv:_ ~region:_ ?profile:_ () = None
let google_adc_token ~getenv:_ () = None
let http ?timeout:_ ?headers:_ ?body:_ ~meth:_ _url = Error ""
let url_encode text = text
