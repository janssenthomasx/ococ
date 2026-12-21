type error = Authorization_error of string
let error_message = function Authorization_error m -> m
