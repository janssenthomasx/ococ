let error_status = function
  | "InvalidRequestError" -> Some 400 | "SessionNotFoundError" -> Some 404
  | "ConflictError" -> Some 409 | "UnknownError" -> Some 500 | _ -> None
type route = { meth : string; pattern : string; operation : string }
