type failure = { message : string; type_ : string }

let failure ?(type_ = "tool.execution") message = { message; type_ }
