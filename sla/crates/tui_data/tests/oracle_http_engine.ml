type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
  too_large : bool;
  engine : Sqrequest.engine;
}
let request ~method_:_ ~url:_ ~headers:_ ~body:_ ~redirects:_ ~curl_argv:_
    ~deadline:_ () : (collected, string) result =
  Error "stub"
let split_head _ = None
