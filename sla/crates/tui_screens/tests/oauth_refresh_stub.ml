type error = Authorization_error of string
let error_message = function Authorization_error m -> m
let resolve _store ?lock_dir:_ ~now_ms:_ ~id:_ ~refresh_impl:_ () = Ok None
